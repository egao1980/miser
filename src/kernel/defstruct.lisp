(defpackage #:miser-internal/kernel/defstruct
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/kernel/early-macros #:source-location-arguments)
  (:export
   #:find-layout
   #:structure-defined-p
   #:typed-structure-p
   #:*structure-class-redefined-hook*
   #:structure-constructor
   #:layout-of
   #:layout-p
   #:layout-name
   #:layout-parent
   #:layout-inherits
   #:layout-depth
   #:layout-length
   #:layout-slots
   #:layout-class
   #:layout-wrapper
   #:layout-print-function
   #:layout-print-object
   #:layout-includes-p
   #:structure-ref
   #:structure-set
   #:slot-description-name
   #:slot-description-index
   #:slot-description-initform
   #:slot-description-type
   #:slot-description-read-only
   #:slot-description-accessor
   #:structure-function)
  (:documentation
   "DEFSTRUCT, and the representation of structures that the rest of Miser,
CLOS among it, relies on.

A structure instance is a STRUCTURE-INSTANCE object: its layout slot holds
its LAYOUT, and its slots follow, numbered from 0 for STRUCTURE-REF. A layout
is itself a structure instance, whose layout is the layout of LAYOUT. It
records the structure's name, the layout of its :include parent (every
structure includes STRUCTURE-OBJECT, whose parent is NIL), the vector of the
layouts it inherits from STRUCTURE-OBJECT down to itself, its depth in that
vector, its number of slots, its slot descriptions, its class, and the
wrapper with which CLOS dispatches on its instances, both NIL until CLOS
sets them. FIND-LAYOUT finds the layout of a structure name.

A slot description is a list (name index initform type read-only accessor),
read with the SLOT-DESCRIPTION- functions.

The accessors, predicate, and copier of a structure are closures made when
the DEFSTRUCT form is loaded, and its constructors are compiled functions.
The structure's description, a property list, is recorded on its name at
compile time as well as load time, so that :INCLUDE works in later forms of
the same file. After loading a structure with a layout, only the fields for
:INCLUDE, #S, and redefinition are retained. At compile time and load time,
the property STRUCTURE-FUNCTION of each accessor of a structure without :TYPE
is set to (structure . code), where (ash code -1) is the slot index and bit 0
is 1 when writable, and that of its predicate to structure, so that the
compiler can open-code later calls of them as STRUCT-REF, STRUCT-SET, and
STRUCT-TYPEP instructions, as the standard allows; redefining such a function
removes the property, and stripping removes it with the compiler.

This file is loaded into the host as well as cross-compiled, so it defines
no function of COMMON-LISP; COPY-STRUCTURE is in objects.lisp."))

(in-package #:miser-internal/kernel/defstruct)

;;;; Layouts

(defconstant +layout-length+ 10
  "The number of slots of a layout.")

;;; The VM reads the name, inherits, and length slots of a layout to test an
;;; instance's structure, so their numbers come from src/layout.lisp.
(defconstant +layout-name-slot+ #.(miser-internal/layout:constant-value 'miser-internal/layout::layout-name-slot))
(defconstant +layout-inherits-slot+
  #.(miser-internal/layout:constant-value 'miser-internal/layout::layout-inherits-slot))
(defconstant +layout-length-slot+
  #.(miser-internal/layout:constant-value 'miser-internal/layout::layout-length-slot))

(declaim (inline %layout-slot))

(defun %layout-slot (layout index)
  (%object-ref-x layout (+ index 2)))

(defun %set-layout-slot (layout index value)
  (%object-set-x layout (+ index 2) value))

(defun find-layout (name &optional errorp)
  "Return the layout of the structure named NAME, or NIL; if ERRORP, signal an
error instead of returning NIL."
  (cond ((get name 'layout))
        (errorp (error "~S does not name a structure." name))
        (t nil)))

(defun structure-constructor (name)
  "Return the name of a keyword constructor of the structure NAME, the function
that #S calls, or NIL if NAME names no structure or it has none."
  (let ((description (get name 'structure-description)))
    (and description
         (not (getf description ':type))
         (getf description ':constructor))))

(defun layout-of (object)
  "Return the layout of OBJECT if it is a structure instance, else NIL."
  (cond ((%typep object ':structure) (%object-ref object ':structure-instance ':layout))
        (t nil)))

(defun layout-p (object)
  "True if OBJECT is a layout."
  (let ((layout (layout-of object)))
    (and layout (eq layout (get 'layout 'layout)))))

(defun %check-layout (object)
  (unless (layout-p object)
    (error 'type-error :datum object :expected-type 'layout))
  object)

(defun layout-name (layout)
  "Return the name of the structure that LAYOUT describes."
  (%layout-slot (%check-layout layout) +layout-name-slot+))

(defun layout-parent (layout)
  "Return the layout of the :INCLUDE parent of LAYOUT's structure, or NIL for
STRUCTURE-OBJECT."
  (%layout-slot (%check-layout layout) 1))

(defun layout-inherits (layout)
  "Return a simple vector of the layouts from STRUCTURE-OBJECT down to LAYOUT."
  (%layout-slot (%check-layout layout) +layout-inherits-slot+))

(defun layout-depth (layout)
  "Return the position of LAYOUT in its LAYOUT-INHERITS vector."
  (%layout-slot (%check-layout layout) 3))

(defun layout-length (layout)
  "Return the number of slots of the instances of LAYOUT."
  (%layout-slot (%check-layout layout) +layout-length-slot+))

(defun layout-slots (layout)
  "Return the slot descriptions of LAYOUT, inherited slots first."
  (%layout-slot (%check-layout layout) 5))

(defun layout-class (layout)
  "Return the class that CLOS made for LAYOUT, or NIL."
  (%layout-slot (%check-layout layout) 6))

(defun %set-layout-class (layout class)
  (%set-layout-slot (%check-layout layout) 6 class)
  class)

(miser-internal/kernel/setf::%install-setf-expander
 'layout-class (miser-internal/kernel/setf::%simple-expander '%set-layout-class))

(declaim (inline layout-wrapper))
(defun layout-wrapper (layout)
  "Return the wrapper that CLOS keeps in LAYOUT for its instances, or NIL.
LAYOUT is not checked, so that the wrapper of an instance is two loads away."
  (%layout-slot layout 9))

(defun %set-layout-wrapper (layout wrapper)
  (%set-layout-slot (%check-layout layout) 9 wrapper)
  wrapper)

(miser-internal/kernel/setf::%install-setf-expander
 'layout-wrapper (miser-internal/kernel/setf::%simple-expander '%set-layout-wrapper))

(defun layout-print-function (layout)
  "Return the :PRINT-FUNCTION of LAYOUT's structure, a function designator of
an object, a stream, and a depth, or NIL."
  (%layout-slot (%check-layout layout) 7))

(defun layout-print-object (layout)
  "Return the :PRINT-OBJECT of LAYOUT's structure, a function designator of an
object and a stream, or NIL."
  (%layout-slot (%check-layout layout) 8))

(defun layout-includes-p (layout ancestor)
  "True if the structure of LAYOUT is the structure of ANCESTOR or includes it."
  (or (eq layout ancestor)
      (let ((inherits (%layout-slot layout +layout-inherits-slot+))
            (depth (%layout-slot ancestor 3)))
        (and (< depth (%header-info inherits))
             (eq (svref inherits depth) ancestor)))))

(defun %make-layout (name parent length slots)
  "Return a new layout. PARENT is a layout, or NIL for STRUCTURE-OBJECT."
  (let ((layout (%allocate ':structure-instance +layout-length+))
        (layout-layout (or (get 'layout 'layout) (%bootstrap-layouts))))
    (%object-set layout ':structure-instance ':layout layout-layout)
    (%fill-layout layout name parent length slots)
    layout))

(defun %fill-layout (layout name parent length slots)
  (let* ((depth (cond (parent (+ (%layout-slot parent 3) 1)) (t 0)))
         (inherits (%allocate-vector ':simple-vector (+ depth 1))))
    (dotimes (i depth)
      (%set-svref inherits i (svref (%layout-slot parent +layout-inherits-slot+) i)))
    (%set-svref inherits depth layout)
    (%set-layout-slot layout +layout-name-slot+ name)
    (%set-layout-slot layout 1 parent)
    (%set-layout-slot layout +layout-inherits-slot+ inherits)
    (%set-layout-slot layout 3 depth)
    (%set-layout-slot layout +layout-length-slot+ length)
    (%set-layout-slot layout 5 slots)
    layout))

(defun %bootstrap-layouts ()
  "Make the layouts of STRUCTURE-OBJECT and LAYOUT, and return the latter."
  (let ((root (%allocate ':structure-instance +layout-length+))
        (layout-layout (%allocate ':structure-instance +layout-length+))
        (index -1))
    (%object-set root ':structure-instance ':layout layout-layout)
    (%object-set layout-layout ':structure-instance ':layout layout-layout)
    (%fill-layout root 'structure-object nil 0 '())
    (%fill-layout layout-layout 'layout root +layout-length+
                  (mapcar (lambda (name)
                            (setq index (+ index 1))
                            (list name index nil t nil nil))
                          '(name parent inherits depth length slots class print-function
                            print-object wrapper)))
    (setf (get 'structure-object 'layout) root
          (get 'layout 'layout) layout-layout)
    layout-layout))

;;;; Slots

(defun slot-description-name (slot)
  "Return the name of the structure slot described by SLOT."
  (car slot))

(defun slot-description-index (slot)
  "Return the number of SLOT among its structure's slots, for STRUCTURE-REF."
  (car (cdr slot)))

(defun slot-description-initform (slot)
  "Return the initform of SLOT."
  (car (cdr (cdr slot))))

(defun slot-description-type (slot)
  "Return the declared type of SLOT."
  (car (cdr (cdr (cdr slot)))))

(defun slot-description-read-only (slot)
  "True if SLOT is read-only."
  (car (cdr (cdr (cdr (cdr slot))))))

(defun slot-description-accessor (slot)
  "Return the name of SLOT's accessor, or NIL."
  (car (cdr (cdr (cdr (cdr (cdr slot)))))))

(defun %structure-type-error (object layout)
  (error 'type-error :datum object :expected-type (%layout-slot layout +layout-name-slot+)))

(defun structure-ref (instance index)
  "Return slot INDEX of the structure INSTANCE."
  (let ((layout (layout-of instance)))
    (unless (and layout (< -1 index (%layout-slot layout +layout-length-slot+)))
      (error "~S has no slot ~S." instance index))
    (%object-ref-x instance (+ index 2))))

(defun structure-set (instance index value)
  "Set slot INDEX of the structure INSTANCE to VALUE, and return VALUE."
  (let ((layout (layout-of instance)))
    (unless (and layout (< -1 index (%layout-slot layout +layout-length-slot+)))
      (error "~S has no slot ~S." instance index))
    (%object-set-x instance (+ index 2) value)
    value))

(miser-internal/kernel/setf::%install-setf-expander
 'structure-ref (miser-internal/kernel/setf::%simple-expander 'structure-set))

(declaim (inline %instance-of-p))
(defun %instance-of-p (object layout)
  "True if OBJECT is a structure instance whose layout is LAYOUT or includes
it. It is inline, and tests inclusion as LAYOUT-INCLUDES-P does, so that
accessors and predicates make no further call, even when the answer is no."
  (and (%typep object ':structure)
       (let ((actual (%object-ref object ':structure-instance ':layout)))
         (or (eq actual layout)
             (let ((inherits (%layout-slot actual +layout-inherits-slot+))
                   (depth (%layout-slot layout 3)))
               (and (< depth (%header-info inherits))
                    (eq (svref inherits depth) layout)))))))

(defun %reader (layout index)
  (let ((word (+ index 2)))
    (lambda (instance)
      (cond ((%instance-of-p instance layout) (%object-ref-x instance word))
            (t (%structure-type-error instance layout))))))

(defun %writer (layout index)
  (let ((word (+ index 2)))
    (lambda (value instance)
      (cond ((%instance-of-p instance layout)
             (%object-set-x instance word value)
             value)
            (t (%structure-type-error instance layout))))))

(defun %typed-reader (type index)
  (cond ((eq type 'list) (lambda (instance) (nth index instance)))
        (t (lambda (instance) (%aref1 instance index)))))

(defun %typed-writer (type index)
  (cond ((eq type 'list) (lambda (value instance) (setf (nth index instance) value)))
        (t (lambda (value instance)
             (%set-aref1 instance index value)
             value))))

(defun %copy-instance (instance)
  (let* ((count (%header-info instance))
         (copy (%allocate ':structure-instance count)))
    (%object-set copy ':structure-instance ':layout
                 (%object-ref instance ':structure-instance ':layout))
    (dotimes (i count copy)
      (%object-set-x copy (+ i 2) (%object-ref-x instance (+ i 2))))))

(defun %copier (layout)
  "Return the copier of the structures of LAYOUT, which accepts those of the
structures that include it too."
  (lambda (instance)
    (cond ((%instance-of-p instance layout) (%copy-instance instance))
          (t (%structure-type-error instance layout)))))

(defun %typed-copier (copy-fn)
  "Return a distinct copier closure delegating to COPY-FN for a typed structure."
  (lambda (object)
    (funcall copy-fn object)))

;;;; Definition

(defun structure-defined-p (name)
  "True if NAME names a structure defined by DEFSTRUCT."
  (and (symbolp name) (get name 'structure-description) t))

(defun typed-structure-p (name)
  "True if NAME names a :TYPE LIST or :TYPE VECTOR structure defined by DEFSTRUCT."
  (let ((description (and (symbolp name) (get name 'structure-description))))
    (and description (getf description ':type) t)))

(defvar *structure-class-redefined-hook* nil
  "Hook called by %DEFINE-STRUCTURE with (name layout source-file source-position)
so CLOS updates any realized structure class immediately.")

(defun %define-structure (description print-function print-object
                          &optional source-file source-position)
  "Define the structure DESCRIPTION, a property list that DEFSTRUCT makes, when
the DEFSTRUCT form is loaded: record it, make or update its layout unless it
has a :TYPE, and install its accessors, predicate, and copier. Return its name."
  (let* ((name (getf description ':name))
         (type (getf description ':type))
         (include (getf description ':include))
         (slots (getf description ':slots))
         (predicate (getf description ':predicate))
         (copier (getf description ':copier))
         (layout (and (not type) (%ensure-layout name include slots))))
    (%clear-structure-functions name)
    (setf (get name 'structure-description)
          (cond (type description)
                (predicate
                 (list ':include include ':slots slots
                       ':constructor (getf description ':constructor)
                       ':predicate predicate))
                (t
                 (list ':include include ':slots slots
                       ':constructor (getf description ':constructor)))))
    (cond (layout
           (%set-object-source layout source-file source-position)
           (let ((hook (and (boundp '*structure-class-redefined-hook*)
                            *structure-class-redefined-hook*)))
             (cond (hook (funcall hook name layout source-file source-position))
                   (t (let ((class (layout-class layout)))
                        (when class
                          (%set-object-source class source-file source-position))))))
           (%set-definition-source name ':typed-structure nil nil))
          (t (%set-definition-source name ':typed-structure source-file source-position)))
    (when layout
      (let ((parent (%layout-slot layout 1)))
        ;; A structure that names neither printer inherits its parent's.
        (cond ((or print-function print-object (null parent))
               (%set-layout-slot layout 7 print-function)
               (%set-layout-slot layout 8 print-object))
              (t (%set-layout-slot layout 7 (%layout-slot parent 7))
                 (%set-layout-slot layout 8 (%layout-slot parent 8))))))
    (dolist (slot slots)
      (let ((accessor (slot-description-accessor slot))
            (index (slot-description-index slot)))
        (when (and accessor (not (%inherited-accessor-p include slot)))
          (let ((reader (cond (layout (%reader layout index))
                              (t (%typed-reader type index)))))
            (%defun accessor reader)
            (%set-object-source reader source-file source-position t))
          (unless (slot-description-read-only slot)
            (let ((writer (cond (layout (%writer layout index))
                                (t (%typed-writer type index)))))
              (%defun (list 'setf accessor) writer)
              (%set-object-source writer source-file source-position t))))))
    (when predicate
      (let ((fn (let ((index (getf description ':name-index)))
                  (cond (layout (lambda (object) (%instance-of-p object layout)))
                        ((eq type 'list)
                         (lambda (object)
                           (let ((tail object))
                             (dotimes (i index)
                               (setq tail (and (consp tail) (cdr tail))))
                             (and (consp tail) (eq (car tail) name)))))
                        (t (lambda (object)
                             ;; A vector that holds a name has elements of type T.
                             (and (vectorp object)
                                  (eq (array-element-type object) 't)
                                  (< index (length object))
                                  (eq (%aref1 object index) name))))))))
        (%defun predicate fn)
        (%set-object-source fn source-file source-position t)))
    (when layout
      (%note-structure-functions description))
    (when copier
      (let ((fn (cond (layout (%copier layout))
                      ((eq type 'list) (%typed-copier #'copy-list))
                      (t (%typed-copier #'copy-seq)))))
        (%defun copier fn)
        (%set-object-source fn source-file source-position t)))
    name))

(defun %forget-if-owned (symbol name)
  (let ((record (and symbol (get symbol 'structure-function))))
    (when (and record (eq (cond ((consp record) (car record)) (t record)) name))
      (remprop symbol 'structure-function))))

(defun %clear-structure-functions (name)
  "Remove the property STRUCTURE-FUNCTION from the accessors and predicate
recorded for the structure NAME."
  (let ((old (get name 'structure-description)))
    (when (and old (not (getf old ':type)))
      (dolist (slot (getf old ':slots))
        (%forget-if-owned (slot-description-accessor slot) name))
      (%forget-if-owned (getf old ':predicate) name))))

(defun %note-structure-functions (description)
  "Update the property STRUCTURE-FUNCTION for the functions that DESCRIPTION
defines: set it on the own accessors and predicate of an untyped structure, and
clear it on any other functions DESCRIPTION defines."
  (let ((name (getf description ':name))
        (type (getf description ':type))
        (include (getf description ':include))
        (predicate (getf description ':predicate))
        (copier (getf description ':copier)))
    (dolist (slot (getf description ':slots))
      (let ((accessor (slot-description-accessor slot)))
        (when (and accessor (not (%inherited-accessor-p include slot)))
          (cond (type
                 (when (get accessor 'structure-function)
                   (remprop accessor 'structure-function)))
                (t (setf (get accessor 'structure-function)
                         (cons name
                               (logior (ash (slot-description-index slot) 1)
                                       (cond ((slot-description-read-only slot) 0)
                                             (t 1))))))))))
    (when predicate
      (cond (type
             (when (get predicate 'structure-function)
               (remprop predicate 'structure-function)))
            (t (setf (get predicate 'structure-function) name))))
    (when (and copier (get copier 'structure-function))
      (remprop copier 'structure-function))))

(defun %inherited-accessor-p (parent slot)
  "True if the structure PARENT, or one it includes, has an accessor of the
same name as SLOT's for the slot SLOT inherits. The standard says that such an
accessor is inherited, not defined again."
  (loop
    (let ((description (and parent (get parent 'structure-description))))
      (unless description
        (return nil))
      (dolist (inherited (getf description ':slots))
        (when (and (eq (car inherited) (car slot))
                   (eq (slot-description-accessor inherited) (slot-description-accessor slot)))
          (return-from %inherited-accessor-p t)))
      (setq parent (getf description ':include)))))

(defvar *redefinition-handler* nil
  "A function of the name of a structure that is being redefined incompatibly
and whether its instances keep their number of slots. It signals a continuable
error, and returns :REPLACE to give the structure a new layout or :UPDATE to
update its layout in place. Until kernel/objects.lisp sets it, NIL, which
gives the structure a new layout.")

(defun %ensure-layout (name parent-name slots)
  "Return the layout of the structure NAME, reusing the existing one if its
parent and slots are unchanged. Otherwise *REDEFINITION-HANDLER*, if set,
chooses between a new layout, which the existing instances do not have, and
the old one updated in place."
  (unless (get 'structure-object 'layout)
    (%bootstrap-layouts))
  (let ((old (get name 'layout))
        (parent (find-layout (or parent-name 'structure-object) t))
        (length (list-length slots)))
    (cond ((and old
                (eq (%layout-slot old 1) parent)
                (equal (mapcar 'car (%layout-slot old 5)) (mapcar 'car slots)))
           (%set-layout-slot old 5 slots)
           old)
          ((and old
                *redefinition-handler*
                (eq (funcall *redefinition-handler* name
                             (= length (%layout-slot old +layout-length-slot+)))
                    ':update))
           ;; CLOS makes the structure's class again from the new slots.
           (%set-layout-slot old 6 nil)
           (%set-layout-slot old 9 nil)
           (%fill-layout old name parent length slots))
          (t (setf (get name 'layout) (%make-layout name parent length slots))))))

;;;; The macro

(defun %option-name (option)
  (cond ((consp option) (car option))
        (t option)))

(defun %symbol (&rest parts)
  "Intern the concatenation of PARTS, strings or symbols, in *PACKAGE*."
  (intern (apply 'concatenate 'string (mapcar 'string parts))))

(defun %parse-slot (spec index conc-name)
  "Return the description of the slot SPEC, numbered INDEX."
  (let ((name (cond ((consp spec) (car spec)) (t spec)))
        (initform (cond ((consp spec) (car (cdr spec))) (t nil)))
        (options (cond ((consp spec) (cdr (cdr spec))) (t '()))))
    (list name index initform (getf options ':type t) (getf options ':read-only)
          (cond (conc-name (%symbol conc-name name)) (t name)))))

(defun %include-slots (parent overrides conc-name)
  "Return the descriptions of the slots inherited from PARENT, with the
initforms and options of OVERRIDES, and accessors named with CONC-NAME. An
override names its slot by a symbol of the same name, perhaps in another
package; the slot keeps the name it has in PARENT."
  (let ((description (get parent 'structure-description)))
    (unless description
      (error "Cannot include ~S, which is not a known structure." parent))
    (mapcar (lambda (slot)
              (let ((override (find-if (lambda (spec)
                                         (string= (cond ((consp spec) (car spec)) (t spec))
                                                  (car slot)))
                                       overrides)))
                (cond (override
                       (let* ((options (cond ((consp override) (cdr (cdr override))) (t '())))
                              (read-only (slot-description-read-only slot)))
                         ;; An included slot that is read-only stays so, and
                         ;; keeps its type unless the override narrows it.
                         (when (and read-only (get-properties options '(:read-only))
                                    (not (getf options ':read-only)))
                           (error "DEFSTRUCT: the slot ~S of ~S is read-only, and stays so."
                                  (car slot) parent))
                         (%parse-slot (list (car slot)
                                            (cond ((consp override) (car (cdr override)))
                                                  (t nil))
                                            ':type (getf options ':type
                                                         (slot-description-type slot))
                                            ':read-only (or read-only
                                                            (getf options ':read-only)))
                                      (car (cdr slot)) conc-name)))
                      (t (%parse-slot (list (car slot) (car (cdr (cdr slot)))
                                            ':type (car (cdr (cdr (cdr slot))))
                                            ':read-only (car (cdr (cdr (cdr (cdr slot))))))
                                      (car (cdr slot)) conc-name)))))
            (getf description ':slots))))

(defun %parse-defstruct (name-and-options slot-specs)
  "Return the description of a structure, and its constructors as a list of
(name lambda-list-or-:keyword)."
  (let* ((name (cond ((consp name-and-options) (car name-and-options))
                     (t name-and-options)))
         (options (cond ((consp name-and-options) (cdr name-and-options)) (t '())))
         (conc-name (concatenate 'string (string name) "-"))
         (constructors '())
         (default-constructor t)
         (predicate t)
         (predicate-supplied nil)
         (copier (%symbol "COPY-" name))
         (include nil)
         (type nil)
         (element-type nil)
         (named nil)
         (offset 0)
         (print-function nil)
         (print-object nil))
    (dolist (option options)
      (let ((key (%option-name option))
            (arguments (cond ((consp option) (cdr option)) (t '()))))
        (case key
          ((:conc-name) (setq conc-name (and arguments (car arguments)
                                             (string (car arguments)))))
          ((:constructor)
           (cond ((null arguments) (push (list (%symbol "MAKE-" name) ':keyword) constructors))
                 ((null (car arguments)) (setq default-constructor nil))
                 ((cdr arguments) (push (list (car arguments) (car (cdr arguments))) constructors))
                 (t (push (list (car arguments) ':keyword) constructors))))
          ((:predicate) (setq predicate (cond (arguments (car arguments)) (t t))
                              predicate-supplied t))
          ((:copier) (setq copier (cond (arguments (car arguments)) (t copier))))
          ((:include) (setq include arguments))
          ((:type) (setq type (car arguments)))
          ((:named) (setq named t))
          ((:initial-offset) (setq offset (car arguments)))
          ((:print-function) (setq print-function (or (car arguments) t)))
          ((:print-object) (setq print-object (or (car arguments) t)))
          (otherwise (error "Unknown DEFSTRUCT option ~S." option)))))
    (when (and (consp type) (eq (car type) 'vector))
      (setq element-type (cond ((member (car (cdr type)) '(nil *)) t)
                               (t (car (cdr type))))
            type 'vector))
    (when (eq type 'vector)
      (setq element-type (or element-type t)))
    (when (and (not type) (or named (/= offset 0)))
      (error "DEFSTRUCT of ~S: :NAMED and :INITIAL-OFFSET need :TYPE." name))
    (when (and type (not named) predicate-supplied predicate)
      (error "DEFSTRUCT of ~S: a structure with :TYPE needs :NAMED to have a predicate." name))
    (when (and named (eq type 'vector)
               (not (typep name (upgraded-array-element-type element-type))))
      (error "DEFSTRUCT of ~S: a vector of ~S cannot hold the name of a :NAMED structure."
             name element-type))
    ;; The slots of a structure with :TYPE are numbered by their positions in
    ;; its list or vector, which starts with that of an included structure and
    ;; continues with the initial offset, the name if it is named, and its own
    ;; slots.
    (let* ((parent (and include (get (car include) 'structure-description)))
           (inherited (cond (include (%include-slots (car include) (cdr include) conc-name))
                            (t '())))
           (start (cond ((null include) 0)
                        (type (getf parent ':size 0))
                        (t (length inherited))))
           (name-index (and type named (+ start offset)))
           (first-index (+ start (cond (type offset) (t 0)) (cond (name-index 1) (t 0))))
           (own (let ((index (- first-index 1)))
                  (mapcar (lambda (spec)
                            (setq index (+ index 1))
                            (%parse-slot spec index conc-name))
                          (remove-if 'stringp slot-specs)))))
      (when (and include (not (and (eq type (getf parent ':type))
                                   (equal element-type (getf parent ':element-type)))))
        (error "DEFSTRUCT of ~S: the :TYPE of an included structure must be the same."
               name))
      (when (and (null constructors) default-constructor)
        (push (list (%symbol "MAKE-" name) ':keyword) constructors))
      (values (list ':name name
                    ':include (car include)
                    ':type type
                    ':element-type element-type
                    ':named named
                    ':name-index name-index
                    ':size (+ first-index (length own))
                    ':cells (append (getf parent ':cells)
                                    (cond (name-index (list (cons name-index name))) (t '())))
                    ':slots (append inherited own)
                    ':predicate (cond ((and type (not named)) nil)
                                      ((eq predicate t) (%symbol name "-P"))
                                      (t predicate))
                    ':copier copier
                    ':constructor (car (find ':keyword constructors :key 'cadr)))
              (reverse constructors)
              print-function
              print-object))))

(defun %slot-variables (slots)
  (mapcar (lambda (slot) (make-symbol (symbol-name (car slot)))) slots))

(defun %constructor-body (description variables)
  "Return the body of a constructor that makes an instance whose slots hold the
values of VARIABLES."
  (let ((name (getf description ':name))
        (type (getf description ':type))
        (element-type (getf description ':element-type)))
    (cond ((and (eq type 'vector) (not (eq element-type t)))
           ;; The elements before the slots that no slot or name fills keep
           ;; the array's initial contents, which are of the element type.
           (let ((vector (gensym "VECTOR")))
             `(let ((,vector (make-array ,(getf description ':size)
                                         :element-type ',element-type)))
                ,@(mapcar (lambda (cell)
                            `(setf (aref ,vector ,(car cell)) ',(cdr cell)))
                          (getf description ':cells))
                ,@(mapcar (lambda (slot variable)
                            `(setf (aref ,vector ,(slot-description-index slot)) ,variable))
                          (getf description ':slots) variables)
                ,vector)))
          (type
           (let ((elements (make-list (getf description ':size))))
             (dolist (cell (getf description ':cells))
               (setf (nth (car cell) elements) (list 'quote (cdr cell))))
             (mapc (lambda (slot variable)
                     (setf (nth (slot-description-index slot) elements) variable))
                   (getf description ':slots) variables)
             `(,(cond ((eq type 'list) 'list) (t 'vector)) ,@elements)))
          (t (let ((instance (gensym "INSTANCE"))
                   (layout (gensym "LAYOUT"))
                   (word 1))
               ;; A DEFSTRUCT that is not at top level defines the layout only
               ;; when it runs, after the LOAD-TIME-VALUE form has been
               ;; evaluated, so the constructor looks the layout up then. It is
               ;; at hand before the object is made so that native code can make
               ;; and fill the object in one step.
               `(let* ((,layout (or (load-time-value (find-layout ',name) t)
                                    (find-layout ',name t)))
                       (,instance (%allocate ':structure-instance ,(length variables))))
                  (%object-set ,instance ':structure-instance ':layout ,layout)
                  ,@(mapcar (lambda (variable)
                              (setq word (+ word 1))
                              `(%object-set-x ,instance ,word ,variable))
                            variables)
                  ,instance))))))

(defun %keyword-constructor (name description)
  (let* ((slots (getf description ':slots))
         (variables (%slot-variables slots)))
    `(defun ,name (&key ,@(mapcar (lambda (slot variable)
                                    (list (list (intern (symbol-name (car slot)) '#:keyword)
                                                variable)
                                          (slot-description-initform slot)))
                                  slots variables))
       ,(%constructor-body description variables))))

(defun %parameter-variable (item)
  "Return the variable of the lambda list parameter ITEM."
  (cond ((atom item) item)
        ((consp (car item)) (car (cdr (car item))))
        (t (car item))))

(defun %boa-lambda-list (lambda-list slots)
  "Return LAMBDA-LIST with the slot initforms as the defaults of its optional
and key parameters that have none. A parameter names the slot of the same
name, perhaps in another package."
  (let ((state ':required))
    (mapcar (lambda (item)
              (cond ((member item lambda-list-keywords)
                     (setq state item)
                     item)
                    ((and (member state '(&optional &key)) (or (atom item) (null (cdr item))))
                     (let ((slot (find (%parameter-variable item) slots :key 'car :test 'string=)))
                       (cond (slot (list (cond ((atom item) item) (t (car item)))
                                         (slot-description-initform slot)))
                             (t item))))
                    (t item)))
            lambda-list)))

(defun %lambda-list-variables (lambda-list)
  "Return the variables that LAMBDA-LIST binds, supplied-p variables included."
  (let ((variables '()))
    (dolist (item lambda-list variables)
      (unless (member item lambda-list-keywords)
        (push (%parameter-variable item) variables)
        (when (and (consp item) (cdr (cdr item)))
          (push (car (cdr (cdr item))) variables))))))

(defun %boa-constructor (name lambda-list description)
  (let* ((slots (getf description ':slots))
         (bound (%lambda-list-variables lambda-list))
         (aux (mapcar (lambda (slot)
                        (list (car slot) (slot-description-initform slot)))
                      (remove-if (lambda (slot) (member (car slot) bound :test 'string=))
                                 slots))))
    `(defun ,name (,@(%boa-lambda-list lambda-list slots)
                   ,@(cond ((null aux) '())
                           ((member '&aux lambda-list) aux)
                           (t (cons '&aux aux))))
       ,(%constructor-body description
                           (mapcar (lambda (slot)
                                     (or (find (car slot) bound :test 'string=) (car slot)))
                                   slots)))))

(defmacro defstruct (name-and-options &rest slot-specs &environment env)
  "Define a structure type, with its constructors, predicate, accessors, and
copier, or a named list or vector representation with :TYPE. Its docstring,
kept in the cold section, documents NAME as a structure and, without :TYPE, as
a type."
  (multiple-value-bind (description constructors print-function print-object)
      (%parse-defstruct name-and-options slot-specs)
    (let ((name (getf description ':name))
          (documentation (find-if 'stringp slot-specs)))
      `(progn
         (eval-when (:compile-toplevel)
           (%clear-structure-functions ',name)
           (setf (get ',name 'structure-description) ',description)
           (%note-structure-functions ',description))
         (%define-structure ',description
                            ,(%printer print-function)
                            ,(%printer print-object)
                            ,@(source-location-arguments env))
         ,@(cond (documentation
                  `((%set-documentation ',name 'structure (%cold-string ,documentation))
                    ,@(cond ((getf description ':type) '())
                            (t `((%set-documentation ',name 'type
                                                     (%cold-string ,documentation)))))))
                 (t '()))
         ,@(mapcar (lambda (constructor)
                     (cond ((eq (car (cdr constructor)) ':keyword)
                            (%keyword-constructor (car constructor) description))
                           (t (%boa-constructor (car constructor) (car (cdr constructor))
                                                description))))
                   constructors)
         ',name))))

(defun %printer (option)
  "Return a form for the :PRINT-FUNCTION or :PRINT-OBJECT OPTION."
  (cond ((member option '(nil t)) nil)
        ((symbolp option) (list 'quote option))
        (t (list 'function option))))

;;; Files compiled before packages.lisp, hash-tables.lisp, and pathnames.lisp
;;; call these standard predicates, which a self-hosting image already knows as
;;; structure predicates.
#+miser-xc-host
(dolist (entry '((packagep . package) (hash-table-p . hash-table) (pathnamep . pathname)))
  (setf (get (car entry) 'structure-function) (cdr entry)))
