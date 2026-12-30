(defpackage #:miser-internal/clos/conditions
  (:use #:cl #:miser-internal/clos/metaobjects)
  (:import-from #:miser-internal/kernel/hash-tables #:object-definition-source)
  (:local-nicknames (#:ct #:miser-internal/conditions/types) (#:classes #:miser-internal/clos/classes)
                    (#:dispatch #:miser-internal/clos/dispatch) (#:mop #:miser-mop))
  (:export #:install)
  (:documentation "Give condition descriptions classes and generic accessors without changing their storage."))

(in-package #:miser-internal/clos/conditions)

(defun %slot-args (slot)
  (list ':name (ct:condition-slot-name slot) ':allocation (ct:condition-slot-allocation slot)
        ':initargs (ct:condition-slot-initargs slot) ':type (ct:condition-slot-type slot)
        ':initform (ct:condition-slot-initform slot) ':initfunction (ct:condition-slot-initfunction slot)
        ':documentation (ct:condition-slot-documentation slot)
        ':readers (ct:condition-slot-readers slot) ':writers (ct:condition-slot-writers slot)))

(defun %replace-early-accessor (name lambda-list)
  ;; Only the condition system's pre-CLOS accessors get this handoff. A
  ;; shared reader or writer may already be generic by the time we reach it.
  (unless (instance-of-p (fdefinition name) 'generic-function)
    (dispatch:standard-ensure-generic nil name (list ':lambda-list lambda-list))))

(defun %install-class (description earlyp)
  (with-clos-lock
    (let ((name (ct:condition-class-name description))
          (slots (ct:condition-class-slots description)))
      (when earlyp
        (dolist (slot slots)
          (dolist (reader (ct:condition-slot-readers slot)) (%replace-early-accessor reader '(object)))
          (dolist (writer (ct:condition-slot-writers slot)) (%replace-early-accessor writer '(value object)))))
      (let ((class (cond ((eq name 'condition) (find-class 'condition))
                         (t (mop:ensure-class
                             name :metaclass 'classes:condition-class
                             :direct-superclasses (ct:condition-class-supers description)
                             :direct-default-initargs (ct:condition-class-default-initargs description)
                             :direct-slots (mapcar #'%slot-args slots)
                             :documentation (ct:condition-class-documentation description)))))
            (source (object-definition-source description)))
        (setf (ct:condition-class-clos-class description) class)
        (cond ((consp source) (classes:set-class-source class (car source) (cdr source)))
              (t (classes:set-class-source class nil nil)))
        class))))

(defun install ()
  "Connect existing and future DEFINE-CONDITION definitions to the live class graph."
  (setf ct:*condition-lock-hook* (lambda (thunk) (with-clos-lock (funcall thunk))))
  (ct:install-condition-classes #'%install-class))
