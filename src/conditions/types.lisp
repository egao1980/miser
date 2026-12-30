(defpackage #:miser-internal/conditions/types
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/kernel/early-macros #:source-location-arguments)
  (:import-from #:miser-internal/kernel/lists #:list-remove-if)
  (:import-from #:miser-ext
                #:simple-program-error #:simple-control-error #:simple-storage-condition)
  (:import-from #:miser-sys #:control-stack-exhausted #:interactive-interrupt)
  (:export
   ;; Conditions, for TYPEP and TYPE-OF.
   #:conditionp
   #:condition-type-p
   #:condition-of-type-p
   #:condition-type-name
   ;; Condition types, for the type system and CLOS.
   #:find-condition-class
   #:*condition-class-names*
   #:*definitions*
   #:*condition-lock-hook*
   #:install-condition-classes
   #:allocate-condition
   #:condition-class-of
   #:condition-class-name
   #:condition-class-supers
   #:condition-class-precedence
   #:condition-class-slots
   #:condition-class-default-initargs
   #:condition-class-documentation
   #:condition-class-clos-class
   #:condition-slot-name
   #:condition-slot-initargs
   #:condition-slot-initform
   #:condition-slot-initfunction
   #:condition-slot-readers
   #:condition-slot-writers
   #:condition-slot-allocation
   #:condition-slot-type
   #:condition-slot-documentation
   #:condition-slot-value
   #:condition-slot-boundp
   #:condition-slot-makunbound
   #:print-condition
   #:coerce-to-condition
   #:clear-condition-documentation
   #:call-with-materialized-condition-documentation)
  (:documentation
   "Condition types (sections 9.1.1 and 9.1.2 of the standard): DEFINE-CONDITION,
MAKE-CONDITION, the standard condition types and their readers, and the
condition designators of SIGNAL, ERROR, and their relatives.

Each condition type is described by a CONDITION-CLASS, kept on its name: its
direct supertypes, its precedence list, computed as a class precedence list
is (section 4.3.5), its direct slots, its default initargs, its report, and
its documentation. A slot of a condition type inherits the initargs of the
slots of the same name in its supertypes, and their initform if it has none.
A condition is a structure that holds its CONDITION-CLASS and a property list
of the values of its local slots; a shared slot, allocated :CLASS, keeps its
value in its direct slot. Before CLOS the readers and writers of slots dispatch
on the type of the condition; CLOS replaces them with generic functions.

Conditions are not CLOS instances. Once CLOS exists, it makes a class for each
condition type from its description, and caches it as the description's
CONDITION-CLASS-CLOS-CLASS, so that CLASS-OF and method dispatch treat
condition types as classes; CONDITION-SLOT-VALUE serves SLOT-VALUE."))

(in-package #:miser-internal/conditions/types)

;;;; Descriptions

(defstruct (condition-class (:constructor %make-condition-class
                                (name supers precedence slots default-initargs report
                                 documentation))
                            (:copier nil) (:predicate nil))
  "The description of a condition type: its NAME, the names of its direct
SUPERS, the names in its PRECEDENCE list, from itself to CONDITION, its direct
SLOTS, a list of CONDITION-SLOTs, its direct DEFAULT-INITARGS, a list of
(initarg form function), its REPORT, NIL, a string, or a function designator,
its DOCUMENTATION, its CLOS-CLASS, which is NIL until CLOS makes it, and
EFFECTIVE, its effective slots as MAKE-CONDITION uses them, with the value of
*DEFINITIONS* when they were computed."
  (name nil :read-only t)
  (supers '() :read-only t)
  (precedence '() :read-only t)
  (slots '() :read-only t)
  (default-initargs '() :read-only t)
  (report nil :read-only t)
  (documentation nil)
  (clos-class nil)
  (effective nil))

(defstruct (condition-slot (:constructor %make-condition-slot
                               (name initargs initform initfunction readers writers allocation
                                type documentation))
                           (:copier nil) (:predicate nil))
  "A direct slot of a condition type, as its DEFINE-CONDITION slot options
describe it. INITFUNCTION computes INITFORM, or is NIL if the slot has no
initform. ALLOCATION is :INSTANCE or :CLASS, and SHARED holds the value of a
:CLASS slot, or the unbound marker."
  (name nil :read-only t)
  (initargs '() :read-only t)
  (initform nil :read-only t)
  (initfunction nil :read-only t)
  (readers '() :read-only t)
  (writers '() :read-only t)
  (allocation ':instance :read-only t)
  (type t :read-only t)
  (documentation nil)
  (shared (%unbound-marker)))

(defstruct (%condition (:constructor %make-condition (class slots))
                       (:copier nil) (:predicate conditionp)
                       (:print-object %print-condition))
  "A condition: its CONDITION-CLASS and a property list of its local slots.
CONDITIONP is true of conditions."
  (class nil :read-only t)
  (slots '()))

(defvar *condition-class-names* '()
  "The names of the condition types, latest first. Stripping holds them weakly
while it collects, and drops those whose descriptions it removed.")

(defvar *definitions* 0
  "The number of definitions of condition types so far, which tells whether
the effective slots that a description caches are current.")

(defvar *define-class* nil
  "When CLOS is live, the function that installs a condition type and its accessors.")

(defvar *condition-lock-hook* nil
  "When CLOS is live, serializes DEFINE-CONDITION under *CLOS-LOCK*.")

(defun %description-for-class (class)
  ;; The ordinary name path needs only its property; class-object designators
  ;; can use the existing identity links without keeping a second class table.
  (dolist (name *condition-class-names*)
    (let ((description (get name 'condition-class)))
      (when (and description (eq class (condition-class-clos-class description)))
        (return description)))))

(defun find-condition-class (name &optional errorp)
  "Return the condition description designated by a name or CLOS class, or NIL.
If ERRORP is true, signal a type error instead of returning NIL."
  (or (if (symbolp name) (get name 'condition-class) (%description-for-class name))
      (and errorp (error 'simple-type-error :datum name :expected-type '(satisfies condition-type-p)
                                            :format-control "~S does not designate a condition type."
                                            :format-arguments (list name)))))

(defun map-condition-classes (function)
  "Call FUNCTION with the CONDITION-CLASS of each condition type, in the order
in which they were first defined, and return NIL."
  (dolist (name (revappend *condition-class-names* '()) nil)
    (funcall function (find-condition-class name))))

(defun clear-condition-documentation ()
  "Clear docstrings recorded on all condition type and condition slot descriptions."
  (dolist (name *condition-class-names*)
    (let ((description (find-condition-class name)))
      (when description
        (setf (condition-class-documentation description) nil)
        (dolist (slot (condition-class-slots description))
          (setf (condition-slot-documentation slot) nil))))))

(defun call-with-materialized-condition-documentation (decode thunk restore)
  "Call THUNK with cold-section docstring offsets on condition descriptions
decoded by DECODE, restoring them afterward if RESTORE is true."
  (let ((saved-classes '())
        (saved-slots '()))
    (dolist (name *condition-class-names*)
      (let ((description (find-condition-class name)))
        (when description
          (let ((doc (condition-class-documentation description)))
            (when (integerp doc)
              (when restore
                (push (cons description doc) saved-classes))
              (setf (condition-class-documentation description) (funcall decode doc))))
          (dolist (slot (condition-class-slots description))
            (let ((doc (condition-slot-documentation slot)))
              (when (integerp doc)
                (when restore
                  (push (cons slot doc) saved-slots))
                (setf (condition-slot-documentation slot) (funcall decode doc))))))))
    (unwind-protect (funcall thunk)
      (when restore
        (dolist (pair saved-classes)
          (setf (condition-class-documentation (car pair)) (cdr pair)))
        (dolist (pair saved-slots)
          (setf (condition-slot-documentation (car pair)) (cdr pair)))))))

(defun condition-type-p (type)
  "True if TYPE designates a condition type."
  (and (find-condition-class type) t))

(defun condition-class-of (condition)
  "Return the CONDITION-CLASS of the type of CONDITION."
  (%condition-class condition))

(defun allocate-condition (description)
  "Allocate a condition of DESCRIPTION with no local slot values, without running initforms."
  (%make-condition description nil))

(defun condition-type-name (condition)
  "Return the name of the type of CONDITION."
  (condition-class-name (%condition-class condition)))

(defun condition-of-type-p (object type)
  "True if OBJECT is a condition of TYPE or one of its subtypes."
  (and (conditionp object)
       (member (if (symbolp type) type
                   (let ((description (%description-for-class type)))
                     (and description (condition-class-name description))))
               (condition-class-precedence (%condition-class object)))
       t))

;;;; Precedence

(defun %supers (type name supers)
  "Return the names of the direct supertypes of the condition type TYPE, which
are SUPERS if TYPE is NAME, the type being defined."
  (cond ((eq type name) supers)
        (t (condition-class-supers (find-condition-class type t)))))

(defun %preceded-p (type types pairs)
  "True if PAIRS, a list of (before . after), puts one of TYPES before TYPE."
  (dolist (pair pairs nil)
    (when (and (eq (cdr pair) type) (member (car pair) types))
      (return t))))

(defun %choose (candidates result name supers)
  "Return the one of CANDIDATES that is a direct supertype of the rightmost type
that has one in the precedence list so far, of which RESULT is the reverse."
  (dolist (type result (car candidates))
    (dolist (super (%supers type name supers))
      (when (member super candidates)
        (return-from %choose super)))))

(defun %precedence (name supers)
  "Return the precedence list of a condition type NAME whose direct supertypes
are SUPERS: the names of NAME and all its supertypes, in the order of a class
precedence list (section 4.3.5 of the standard)."
  (let ((types (list name))
        (pending (list name))
        (pairs '())
        (result '()))
    (loop
      (when (null pending)
        (return))
      (let ((type (pop pending)))
        (do ((before type (car tail))
             (tail (%supers type name supers) (cdr tail)))
            ((null tail))
          (push (cons before (car tail)) pairs)
          (unless (member (car tail) types)
            (push (car tail) types)
            (push (car tail) pending)))))
    (loop
      (when (null types)
        (return (nreconc result '())))
      (let ((candidates (list-remove-if (lambda (type) (%preceded-p type types pairs)) types)))
        (when (null candidates)
          (error "The supertypes of the condition type ~S have no consistent precedence." name))
        (let ((next (cond ((null (cdr candidates)) (car candidates))
                          (t (%choose candidates result name supers)))))
          (push next result)
          (setq types (list-remove-if (lambda (type) (eq type next)) types)))))))

;;;; Definition

(defvar *accessors* '()
  "A list of (function-name . types), one for each reader and writer of the slots
of condition types, where TYPES maps the names of condition types to the names
of the slots that the function accesses in their conditions.")

(defun install-condition-classes (function)
  "Hand existing conditions to CLOS in definition order, then notify FUNCTION
of new definitions. Its second argument is true only for the initial handoff."
  (map-condition-classes (lambda (description) (funcall function description t)))
  (setq *define-class* function
        *accessors* '()))

(defun %accessor-entry (name)
  "Return the entry of *ACCESSORS* for the function NAME, a symbol or a list
(setf symbol), making it if there is none."
  (dolist (entry *accessors* (car (push (list name) *accessors*)))
    (when (or (eq (car entry) name)
              (and (consp name) (consp (car entry)) (eq (car (cdr (car entry))) (car (cdr name)))))
      (return entry))))

(defun %accessed-slot (entry condition)
  "Return the name of the slot that the reader or writer of ENTRY accesses in
CONDITION: the one it has for the most specific type of CONDITION, as if it
were a generic function with a method for each type."
  (unless (conditionp condition)
    (error 'type-error :datum condition :expected-type 'condition))
  (dolist (type (condition-class-precedence (%condition-class condition))
                (error 'simple-type-error :datum condition
                                          :expected-type `(or ,@(mapcar 'car (cdr entry)))
                                          :format-control "~S does not apply to ~S."
                                          :format-arguments (list (car entry) condition)))
    (let ((pair (assoc type (cdr entry))))
      (when pair
        (return (cdr pair))))))

(defun %define-accessor (name type slot writerp &optional source-file source-position)
  "Make the function NAME read the slot SLOT of conditions of TYPE, or write it if
WRITERP is true, while it accesses the slots of other types as before."
  (let* ((entry (%accessor-entry name))
         (pair (assoc type (cdr entry)))
         (fn (cond (writerp
                    (lambda (value condition)
                      (setf (condition-slot-value condition (%accessed-slot entry condition))
                            value)))
                   (t (lambda (condition)
                        (condition-slot-value condition (%accessed-slot entry condition)))))))
    (cond (pair (rplacd pair slot))
          (t (rplacd entry (acons type slot (cdr entry)))))
    (%defun name fn)
    (%set-object-source fn source-file source-position t)
    name))

(defun %next-condition-definition ()
  (loop
    (let* ((old *definitions*)
           (new (+ old 1)))
      (when (eql (%primitive 'cas-symbol-value '*definitions* old new) old)
        (return new)))))

(defun %record-condition-name (name)
  (loop
    (let ((names *condition-class-names*))
      (when (member name names)
        (return))
      (when (eq (%primitive 'cas-symbol-value '*condition-class-names* names (cons name names))
                names)
        (return)))))

(defun %define-condition (name supers slots default-initargs report documentation
                          &optional source-file source-position)
  "Define the condition type NAME as DEFINE-CONDITION does, with the direct
supertypes SUPERS, the direct SLOTS, the DEFAULT-INITARGS, the REPORT, and the
DOCUMENTATION that a CONDITION-CLASS holds; initialize its new shared slots;
and install the readers and writers of its slots. Return NAME."
  (flet ((define-it ()
           (let ((class (%make-condition-class name supers (%precedence name supers) slots
                                               default-initargs report documentation)))
             (%set-object-source class source-file source-position)
             (setf (get name 'condition-class) class)
             (%record-condition-name name)
             (%next-condition-definition)
             (dolist (entry (%effective-slots class))
               (let ((slot (car entry))
                     (initfunction (car (cdr (cdr entry)))))
                 (when (and (member slot slots) (eq (condition-slot-allocation slot) ':class) initfunction)
                   (setf (condition-slot-shared slot) (funcall initfunction)))))
             (cond (*define-class* (funcall *define-class* class nil))
                   (t (dolist (slot slots)
                        (dolist (reader (condition-slot-readers slot))
                          (%define-accessor reader name (condition-slot-name slot) nil
                                            source-file source-position))
                        (dolist (writer (condition-slot-writers slot))
                          (%define-accessor writer name (condition-slot-name slot) t
                                            source-file source-position))))))))
    (if *condition-lock-hook*
        (funcall *condition-lock-hook* #'define-it)
        (define-it)))
  name)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %slot-form (spec)
    "Return a form that makes the direct slot that the DEFINE-CONDITION slot
SPEC describes."
    (let ((name (cond ((consp spec) (car spec)) (t spec)))
          (initargs '())
          (initform nil)
          (initform-p nil)
          (readers '())
          (writers '())
          (allocation ':instance)
          (type t)
          (documentation nil))
      (do ((tail (cond ((consp spec) (cdr spec)) (t '())) (cdr (cdr tail))))
          ((null tail))
        (let ((value (car (cdr tail))))
          (case (car tail)
            ((:initarg) (push value initargs))
            ((:initform) (setq initform value initform-p t))
            ((:reader) (push value readers))
            ((:writer) (push value writers))
            ((:accessor) (push value readers) (push (list 'setf value) writers))
            ((:allocation) (setq allocation value))
            ((:type) (setq type value))
            ((:documentation) (setq documentation value))
            (otherwise (error "~S is not a slot option of DEFINE-CONDITION." (car tail))))))
      `(%make-condition-slot ',name ',(reverse initargs) ',initform
                             ,(cond (initform-p `(lambda () ,initform)) (t nil))
                             ',(reverse readers) ',(reverse writers) ',allocation ',type
                             ,documentation)))

  (defun %default-initargs-form (initargs)
    "Return a form that makes the list of (initarg form function) for the
property list INITARGS of a :DEFAULT-INITARGS option."
    (let ((forms '()))
      (do ((tail initargs (cdr (cdr tail))))
          ((null tail) `(list ,@(reverse forms)))
        (push `(list ',(car tail) ',(car (cdr tail)) (lambda () ,(car (cdr tail)))) forms))))

  (defun %report-form (report)
    "Return a form for the report that a :REPORT option names. A function name
is looked up when a condition is reported, as in the method of PRINT-OBJECT
that the standard describes."
    (cond ((stringp report) report)
          ((symbolp report) `',report)
          (t `(function ,report)))))

(defun %note-condition-type (name supers)
  "Make NAME a condition type with the direct supertypes SUPERS while a file
that defines it is compiled, unless it is one already or one of SUPERS is not,
so that the forms after its definition can use the type."
  (flet ((note-it ()
           (unless (or (find-condition-class name)
                       (dolist (super supers nil)
                         (unless (find-condition-class super)
                           (return t))))
             (setf (get name 'condition-class)
                   (%make-condition-class name supers (%precedence name supers) '() '() nil nil))
             (%next-condition-definition))))
    (if *condition-lock-hook*
        (funcall *condition-lock-hook* #'note-it)
        (note-it)))
  name)

(defmacro define-condition (name parent-types slot-specs &rest options &environment env)
  "Define NAME as a condition type whose direct supertypes are PARENT-TYPES, or
CONDITION if there are none, with the slots of SLOT-SPECS and the options
:DEFAULT-INITARGS, :REPORT, and :DOCUMENTATION. Return NAME."
  (let ((default-initargs '())
        (report nil)
        (documentation nil)
        (supers (or parent-types '(condition))))
    (dolist (option options)
      (case (car option)
        ((:default-initargs) (setq default-initargs (cdr option)))
        ((:report) (setq report (%report-form (car (cdr option)))))
        ((:documentation) (setq documentation (car (cdr option))))
        (otherwise (error "~S is not an option of DEFINE-CONDITION." option))))
    ;; The cross-compiler, where %NOTE-CONDITION-TYPE is not defined, does not
    ;; need the types of the files it compiles.
    `(progn
       (eval-when (:compile-toplevel)
         (when (fboundp '%note-condition-type)
           (%note-condition-type ',name ',supers)))
       (%define-condition ',name ',supers
                          (list ,@(mapcar '%slot-form slot-specs))
                          ,(%default-initargs-form default-initargs)
                          ,report ,documentation
                          ,@(source-location-arguments env)))))

;;;; Slots

(defun %plist-tail (plist key)
  "Return the tail of PLIST that starts with KEY, or NIL."
  (do ((tail plist (cdr (cdr tail))))
      ((atom tail) nil)
    (when (eq (car tail) key)
      (return tail))))

(defun %shared-slot (condition name)
  "Return the direct slot that holds the value of the slot NAME of CONDITION if
that slot is shared, or NIL."
  (dolist (type (condition-class-precedence (%condition-class condition)) nil)
    (dolist (slot (condition-class-slots (find-condition-class type t)))
      (when (eq (condition-slot-name slot) name)
        (return-from %shared-slot
          (cond ((eq (condition-slot-allocation slot) ':class) slot)
                (t nil)))))))

(defun condition-slot-value (condition name)
  "Return the value of the slot NAME of CONDITION; signal an UNBOUND-SLOT error
if it has none."
  (let ((local (%plist-tail (%condition-slots condition) name)))
    (cond (local (car (cdr local)))
          (t (let ((shared (%shared-slot condition name)))
               (when (or (null shared) (%unboundp (condition-slot-shared shared)))
                 (error 'unbound-slot :name name :instance condition))
               (condition-slot-shared shared))))))

(defun (setf condition-slot-value) (value condition name)
  (let ((local (%plist-tail (%condition-slots condition) name)))
    (cond (local (rplaca (cdr local) value))
          (t (let ((shared (%shared-slot condition name)))
               (cond (shared (setf (condition-slot-shared shared) value))
                     (t (setf (%condition-slots condition)
                              (list* name value (%condition-slots condition))))))))
    value))

(defun condition-slot-boundp (condition name)
  "True if the slot NAME of CONDITION has a value."
  (cond ((%plist-tail (%condition-slots condition) name) t)
        (t (let ((shared (%shared-slot condition name)))
             (and shared (not (%unboundp (condition-slot-shared shared))))))))

(defun condition-slot-makunbound (condition name)
  "Remove the local value of NAME, or unbind its shared slot for all instances."
  (unless (remf (%condition-slots condition) name)
    (let ((shared (%shared-slot condition name)))
      (when shared (setf (condition-slot-shared shared) (%unbound-marker)))))
  condition)

;;;; Making conditions

(defun %initarg-value (initargs keys)
  "Return the value of the leftmost initarg in the property list INITARGS that
is one of KEYS, or the unbound marker."
  (do ((tail initargs (cdr (cdr tail))))
      ((atom tail) (%unbound-marker))
    (when (member (car tail) keys)
      (return (car (cdr tail))))))

(defun %add-default-initargs (class initargs)
  "Return INITARGS followed by the defaults for missing keys, most specific first.
Copy the caller's plist only when adding the first default."
  (let ((end nil))
    (dolist (type (condition-class-precedence class) initargs)
      (dolist (default (condition-class-default-initargs (find-condition-class type t)))
        (unless (%plist-tail initargs (car default))
          (let ((pair (list (car default) (funcall (third default)))))
            (cond (end (rplacd end pair))
                  (t (setq initargs (append initargs pair))))
            (setq end (cdr pair))))))))

(defun %slot-entry (name entries)
  (dolist (entry entries nil)
    (when (eq (condition-slot-name (car entry)) name)
      (return entry))))

(defun %effective-slots (class)
  "Return the slots of the condition type CLASS as a list of (slot initargs
initfunction), one for each slot name: SLOT is the most specific direct slot of
that name, INITARGS are the initargs of all of them, and INITFUNCTION is that
of the most specific one that has an initform. The list is computed again only
after a condition type is defined."
  (let ((epoch *definitions*)
        (cache (condition-class-effective class)))
    (cond ((and cache (eql (car cache) epoch)) (cdr cache))
          (t (let ((entries '()))
               (dolist (type (condition-class-precedence class))
                 (dolist (slot (condition-class-slots (find-condition-class type t)))
                   (let ((entry (%slot-entry (condition-slot-name slot) entries)))
                     (cond ((null entry)
                            (push (list slot (condition-slot-initargs slot)
                                        (condition-slot-initfunction slot))
                                  entries))
                           (t (rplaca (cdr entry)
                                      (append (car (cdr entry)) (condition-slot-initargs slot)))
                              (unless (car (cdr (cdr entry)))
                                (rplaca (cdr (cdr entry)) (condition-slot-initfunction slot))))))))
               (when (eql epoch *definitions*)
                 (setf (condition-class-effective class) (cons epoch entries)))
               entries)))))

(defun make-condition (type &rest initargs)
  "Return a new condition of TYPE, a condition name or class, whose slots are
initialized from INITARGS, else from the default initargs of TYPE, else from
their initforms."
  (let* ((class (find-condition-class type t))
         (initargs (%add-default-initargs class initargs))
         (slots '()))
    (dolist (entry (%effective-slots class))
      (destructuring-bind (slot keys initfunction) entry
        (let ((value (%initarg-value initargs keys)))
          (cond ((eq (condition-slot-allocation slot) ':class)
                 (unless (%unboundp value)
                   (setf (condition-slot-shared slot) value)))
                (t (when (and (%unboundp value) initfunction)
                     (setq value (funcall initfunction)))
                   (unless (%unboundp value)
                     (setq slots (list* (condition-slot-name slot) value slots))))))))
    (%make-condition class slots)))

;;;; Reporting

(defun %report-of (types)
  "Return the report of the first of the condition types TYPES that has one."
  (dolist (type types nil)
    (let ((report (condition-class-report (find-condition-class type t))))
      (when report
        (return report)))))

(defun %report-with (report condition stream)
  (cond ((stringp report) (write-string report stream))
        (t (funcall report condition stream))))

(defun report-condition (condition stream)
  "Write the report of CONDITION, which the most specific of its types that has
one gives, to STREAM."
  (%report-with (%report-of (condition-class-precedence (%condition-class condition)))
                condition stream))

(defun %report-after (type condition stream)
  "Write the report of CONDITION that the types after TYPE in its precedence
list give to STREAM."
  (%report-with (%report-of (cdr (member type (condition-class-precedence
                                               (%condition-class condition)))))
                condition stream))

(defun print-condition (condition stream)
  "Print CONDITION on STREAM, using its inherited report when printing without escapes."
  (cond (*print-readably* (error 'print-not-readable :object condition))
        (*print-escape* (format stream "#<~S ~X>" (condition-type-name condition)
                                (%primitive 'address condition)))
        (t (report-condition condition stream)))
  condition)

(defun %print-condition (condition stream)
  (cond (*define-class* (print-object condition stream))
        (t (print-condition condition stream))))

;;;; Condition designators

(defun coerce-to-condition (datum arguments default-type operator)
  "Return the condition that DATUM and ARGUMENTS designate for OPERATOR, such as
ERROR (section 9.1.2.1 of the standard): DATUM if it is a condition; a new
condition of the type DATUM names, with the initargs ARGUMENTS; or a new
condition of DEFAULT-TYPE with DATUM, a format control, and the format
arguments ARGUMENTS. Only CERROR accepts arguments with a condition."
  (cond ((conditionp datum)
         (when (and arguments (not (eq operator 'cerror)))
           (error 'simple-type-error :datum arguments :expected-type 'null
                                     :format-control "~S was given the arguments ~S with the condition ~S."
                                     :format-arguments (list operator arguments datum)))
         datum)
        ((symbolp datum) (apply 'make-condition datum arguments))
        ((or (simple-string-p datum) (functionp datum) (stringp datum))
         (make-condition default-type ':format-control datum ':format-arguments arguments))
        (t (error 'simple-type-error :datum datum :expected-type '(or condition symbol string function)
                                     :format-control "~S is not a condition designator for ~S."
                                     :format-arguments (list datum operator)))))

;;;; The standard condition types

(%define-condition 'condition '() '() '()
                   (lambda (condition stream)
                     (format stream "Condition of type ~S was signaled."
                             (condition-type-name condition)))
                   nil)

(define-condition warning (condition) ())
(define-condition style-warning (warning) ())
(define-condition serious-condition (condition) ())
(define-condition error (serious-condition) ())
(define-condition storage-condition (serious-condition) ())
(define-condition program-error (error) ())
(define-condition control-error (error) ())
(define-condition parse-error (error) ())

(define-condition simple-condition (condition)
  ((format-control :initarg :format-control :initform nil
                   :reader simple-condition-format-control)
   (format-arguments :initarg :format-arguments :initform '()
                     :reader simple-condition-format-arguments))
  (:report (lambda (condition stream)
             (let ((control (simple-condition-format-control condition)))
               (cond (control (apply 'format stream control
                                     (simple-condition-format-arguments condition)))
                     (t (%report-after 'simple-condition condition stream)))))))

(define-condition simple-warning (simple-condition warning) ())
(define-condition simple-error (simple-condition error) ())

(define-condition type-error (error)
  ((datum :initarg :datum :reader type-error-datum)
   (expected-type :initarg :expected-type :reader type-error-expected-type))
  (:report (lambda (condition stream)
             (format stream "The value ~S is not of type ~S." (type-error-datum condition)
                     (type-error-expected-type condition)))))

(define-condition simple-type-error (simple-condition type-error) ())

(define-condition cell-error (error)
  ((name :initarg :name :reader cell-error-name)))

(define-condition unbound-variable (cell-error) ()
  (:report (lambda (condition stream)
             (format stream "The variable ~S is unbound." (cell-error-name condition)))))

(define-condition undefined-function (cell-error) ()
  (:report (lambda (condition stream)
             (format stream "The function ~S is undefined." (cell-error-name condition)))))

(define-condition unbound-slot (cell-error)
  ((instance :initarg :instance :reader unbound-slot-instance))
  (:report (lambda (condition stream)
             (format stream "The slot ~S of ~S is unbound." (cell-error-name condition)
                     (unbound-slot-instance condition)))))

(define-condition arithmetic-error (error)
  ((operation :initarg :operation :initform nil :reader arithmetic-error-operation)
   (operands :initarg :operands :initform '() :reader arithmetic-error-operands))
  (:report (lambda (condition stream)
             (let ((operation (arithmetic-error-operation condition))
                   (operands (arithmetic-error-operands condition)))
               (format stream "Arithmetic error ~S signaled" (condition-type-name condition))
               (when operation (format stream " by ~S" operation))
               (when operands (format stream " on ~S" operands))
               (write-char #\. stream)))))

(define-condition division-by-zero (arithmetic-error) ())
(define-condition floating-point-invalid-operation (arithmetic-error) ())
(define-condition floating-point-inexact (arithmetic-error) ())
(define-condition floating-point-overflow (arithmetic-error) ())
(define-condition floating-point-underflow (arithmetic-error) ())

(define-condition package-error (error)
  ((package :initarg :package :reader package-error-package))
  (:report (lambda (condition stream)
             (format stream "Error concerning the package ~S."
                     (package-error-package condition)))))

(define-condition stream-error (error)
  ((stream :initarg :stream :reader stream-error-stream))
  (:report (lambda (condition stream)
             (format stream "Error on the stream ~S." (stream-error-stream condition)))))

(define-condition end-of-file (stream-error) ()
  (:report (lambda (condition stream)
             (format stream "Unexpected end of file on ~S." (stream-error-stream condition)))))

(define-condition reader-error (parse-error stream-error) ())

(define-condition file-error (error)
  ((pathname :initarg :pathname :reader file-error-pathname))
  (:report (lambda (condition stream)
             (format stream "Error on the file ~S." (file-error-pathname condition)))))

(define-condition print-not-readable (error)
  ((object :initarg :object :reader print-not-readable-object))
  (:report (lambda (condition stream)
             (let ((*print-readably* nil))
               (format stream "~S cannot be printed readably."
                       (print-not-readable-object condition))))))

;;;; Condition types of Miser's own

(define-condition simple-program-error (simple-condition program-error) ()
  (:documentation "A PROGRAM-ERROR described by a format control and arguments."))

(define-condition simple-control-error (simple-condition control-error) ()
  (:documentation "A CONTROL-ERROR described by a format control and arguments."))

(define-condition simple-storage-condition (simple-condition storage-condition) ()
  (:documentation "A STORAGE-CONDITION described by a format control and arguments."))

(define-condition control-stack-exhausted (storage-condition) ()
  (:report "The control stack is exhausted.")
  (:documentation "Signaled when a call or a dynamic binding needs more stack than there is."))

(define-condition interactive-interrupt (serious-condition) ()
  (:report "Interactive interrupt.")
  (:documentation "Signaled by an interrupt from the user, such as Ctrl-C, before
the debugger is entered with a CONTINUE restart."))
