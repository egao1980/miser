(defpackage #:miser-internal/clos/structures
  (:use #:cl #:miser-internal/clos/storage #:miser-internal/clos/metaobjects)
  (:import-from #:miser-internal/kernel/objects #:allocate-structure)
  (:import-from #:miser-internal/types/classes #:non-structure-layout-p)
  (:import-from #:miser-internal/kernel/primitives #:%set-object-source)
  (:import-from #:miser-internal/kernel/hash-tables #:object-definition-source)
  (:local-nicknames (#:st #:miser-internal/kernel/defstruct) (#:classes #:miser-internal/clos/classes)
                    (#:mop #:miser-mop))
  (:export #:structure-class-for #:read-location #:write-location #:allocate-structure-instance)
  (:documentation "Realize a DEFSTRUCT layout's class on first use, not once per layout at cold init."))

(in-package #:miser-internal/clos/structures)

(defun %slot-args (description)
  (list ':name (st:slot-description-name description)
        ':type (st:slot-description-type description)
        ':initform (st:slot-description-initform description)
        ':readers (list (st:slot-description-accessor description))))

(defun %layout-class (layout)
  (or (st:layout-class layout)
      (with-clos-lock
        (or (st:layout-class layout)
            (let ((resolved
                    (let* ((name (st:layout-name layout))
                           (current-p (eq layout (st:find-layout name)))
                           (class (and current-p (lookup-class name))))
                      (cond ((not current-p) (%realize-layout layout nil nil))
                            ((null class) (%realize-layout layout nil t))
                            ;; Built-in system classes backed by internal DEFSTRUCT layouts
                            ;; (such as READTABLE, PACKAGE, HASH-TABLE, PATHNAME,
                            ;; RANDOM-STATE, RESTART, and STREAM) keep their registered
                            ;; BUILT-IN-CLASS.
                            ((and (eq (class-of class) (find-class 'built-in-class))
                                  (eq (c-name class) name))
                             class)
                            ;; A structure redefined with a new layout has the same
                            ;; class, made again from that layout, if NAME is its proper name.
                            ((and (eq (class-of class) (find-class 'structure-class))
                                  (eq (c-name class) name))
                             (cond ((%realizes-p class layout) class)
                                   (t (%realize-layout layout class t))))
                            ;; The kernel's structures, such as packages and hash tables, are
                            ;; instances of the built-in classes of their names.
                            ((and (eq (class-of class) (find-class 'built-in-class))
                                  (eq (c-name class) name))
                             class)
                            (t (%realize-layout layout nil nil))))))
              (setf (st:layout-class layout) resolved))))))

(defun %realizes-p (class layout)
  "True if the structure class CLASS has the parent and the slots of LAYOUT."
  (let ((wrapper (c-wrapper class))
        (parent (st:layout-parent layout))
        (descriptions (st:layout-slots layout)))
    (and wrapper
         (or (null parent) (equal (c-supers class) (list (%layout-class parent))))
         (= (length (wrapper-slots wrapper)) (length descriptions))
         (every (lambda (description)
                  (let ((slot (find (st:slot-description-name description) (wrapper-slots wrapper)
                                    :key #'s-name)))
                    (and slot (eql (s-location slot) (st:slot-description-index description)))))
                descriptions))))

(defun %realize-layout (layout class &optional (register t))
  "Make the structure class of LAYOUT, or remake CLASS as that class."
  (let* ((name (st:layout-name layout))
         (class (cond (class
                       (dolist (super (c-supers class))
                         (mop:remove-direct-subclass super class))
                       class)
                      ;; The classes of streams are no subclasses of
                      ;; STRUCTURE-OBJECT, so they are built-in like STREAM.
                      (t (classes:empty-class
                          name (find-class (if (non-structure-layout-p layout)
                                               'built-in-class
                                               'structure-class))))))
         (parent-layout (st:layout-parent layout))
         (parent (%layout-class parent-layout))
         (inherited (st:layout-length parent-layout))
         (descriptions (st:layout-slots layout))
         (direct nil))
    (when (eq (class-of class) (find-class 'built-in-class))
      (setq descriptions '()))
    (dolist (d descriptions)
      (when (>= (st:slot-description-index d) inherited)
        (push (classes:new-slot class (%slot-args d) t) direct)))
    (setf (c-supers class) (list parent)
          (c-direct-slots class) (nreverse direct))
    (classes:finalize-class class)
    (dolist (s (wrapper-slots (c-wrapper class)))
      (let ((d (find (s-name s) descriptions :key #'st:slot-description-name)))
        (setf (s-location s) (st:slot-description-index d))))
    (mop:add-direct-subclass parent class)
    (let ((source (object-definition-source layout)))
      (cond ((consp source) (%set-object-source class (car source) (cdr source)))
            (t (%set-object-source class nil nil))))
    (when register
      (set-lookup-class name class))
    class))

(defun structure-class-for (name object)
  "Find the structure class of OBJECT, or that of a named structure when OBJECT is NIL.
Record the class's wrapper in OBJECT's layout, where CLASS-OF finds it next time."
  (let* ((layout (if object (st:layout-of object) (st:find-layout name)))
         (class (and layout (%layout-class layout))))
    (when (and class object)
      (setf (st:layout-wrapper layout) (c-wrapper class)))
    class))

(defun read-location (object index)
  "Read physical structure slot INDEX of OBJECT."
  (st:structure-ref object index))

(defun write-location (object index value)
  "Store VALUE in physical structure slot INDEX of OBJECT."
  (setf (st:structure-ref object index) value))

(defun allocate-structure-instance (class)
  "Allocate fresh storage using CLASS's native structure layout, without running a constructor."
  (allocate-structure (c-name class)))

(defun %refresh-structure-class (name layout source-file source-position)
  "Update any currently active proper structure class for NAME after DEFSTRUCT
runs, leaving aliased or detached structure classes untouched."
  (with-clos-lock
    (let ((class (lookup-class name))
          (struct-meta (find-class 'structure-class nil)))
      (cond ((and class struct-meta
                  (eq (class-of class) struct-meta)
                  (eq (c-name class) name))
             (unless (eq (st:layout-class layout) class)
               (%realize-layout layout class t)
               (setf (st:layout-class layout) class))
             (%set-object-source class source-file source-position))
            ((and (st:layout-class layout)
                  (not (eq (st:layout-class layout) class)))
             (setf (st:layout-class layout) nil
                   (st:layout-wrapper layout) nil))))))

(setq st:*structure-class-redefined-hook* '%refresh-structure-class)
