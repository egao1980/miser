(defpackage #:miser-internal/kernel/setf
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/kernel/early-macros
                #:macro-expander #:check-package-lock #:parse-body #:%set-property
                #:source-location-arguments)
  (:export
   #:vm-root
   #:set-vm-root
   #:layout-number
   #:setf-expander
   #:remove-setf-expander)
  (:documentation
   "Generalized reference (section 5.1 of the standard): SETF and the macros
built on it, DEFSETF, DEFINE-SETF-EXPANDER, GET-SETF-EXPANSION, and the
expanders of the places that exist this early.

A setf expander is a function of a place and an environment that returns the
five values of a setf expansion, kept as the property SETF-EXPANDER of the
accessor's name. A place whose operator has no expander and is not a macro
calls the function named (setf operator), whose function cell is kept as the
property MISER-INTERNAL/KERNEL/PRIMITIVES:SETF-FUNCTION-CELL of the operator.

This file is loaded into the host as well as cross-compiled, so its
expanders, which run in the host when the cross-compiler expands target
code, use only standard functions and functions defined here. It defines no
function of COMMON-LISP; the files that define accessors define their store
functions and expanders."))

(in-package #:miser-internal/kernel/setf)

;;;; The VM's tables

(defparameter *layout-names*
  '#.(mapcar (lambda (table)
               (cons (car table)
                     (mapcar (lambda (entry)
                               (symbol-name (cond ((consp entry) (car entry)) (t entry))))
                             (cdr table))))
             (list (cons ':roots miser-internal/layout:*roots*)
                   (cons ':traps miser-internal/layout:*traps*)
                   (cons ':opcodes miser-internal/layout:*opcodes*)
                   (cons ':primitives miser-internal/layout:*primitives*)
                   (cons ':type-classes miser-internal/layout:*type-classes*)))
  "The names of the entries of some tables of src/layout.lisp, as an alist from
:roots, :traps, :opcodes, :primitives, and :type-classes to lists of strings,
read from layout.lisp when this file is read.")

(defun %layout-position (table name)
  "Return the number of the entry with string NAME in TABLE, or NIL."
  (let ((position 0))
    (dolist (entry (cdr (assoc table *layout-names*)) nil)
      (when (string= entry name)
        (return position))
      (setq position (+ position 1)))))

(defmacro layout-number (table name)
  "The number of NAME in TABLE, one of :roots, :traps, :opcodes, :primitives,
and :type-classes of src/layout.lisp, as a constant."
  (or (%layout-position table (symbol-name name)) (error "~S is not in ~S." name table)))

(defmacro vm-root (name)
  "The value of the VM's image root NAME."
  `(%primitive 'root (layout-number :roots ,name)))

(defmacro set-vm-root (name value)
  "Set the VM's image root NAME to VALUE, and return VALUE."
  `(%primitive 'set-root (layout-number :roots ,name) ,value))

;;;; Expanders

(defun %gensyms (list name)
  (mapcar (lambda (item) (declare (ignore item)) (gensym name)) list))

(defun %function-expansion (place)
  "Return the setf expansion of PLACE as a call of the function (setf operator),
local or global."
  (let ((temporaries (%gensyms (cdr place) "ARG"))
        (store (gensym "NEW")))
    (values temporaries (cdr place) (list store)
            `(funcall #'(setf ,(car place)) ,store ,@temporaries)
            (cons (car place) temporaries))))

(defun %values-expansion (place environment)
  (let ((temporaries '())
        (values '())
        (stores '())
        (store-forms '())
        (access-forms '()))
    (dolist (subplace (cdr place))
      (multiple-value-bind (temps vals subplace-stores store-form access-form)
          (%get-setf-expansion subplace environment)
        (let ((store (cond (subplace-stores (car subplace-stores))
                           (t (gensym "NEW")))))
          (setq temporaries (append temporaries temps (cdr subplace-stores))
                values (append values vals (mapcar (lambda (store) (declare (ignore store)) nil)
                                                   (cdr subplace-stores)))
                stores (append stores (list store))
                store-forms (append store-forms
                                    (list (cond (subplace-stores store-form)
                                                (t `(progn ,store-form ,store)))))
                access-forms (append access-forms (list access-form))))))
    (values temporaries values stores `(values ,@store-forms) `(values ,@access-forms))))

(defun %the-expansion (place environment)
  "Return the setf expansion of PLACE, (THE type place): that of the inner
place, whose new values are checked against the type, as THE checks them,
before they are stored."
  (let ((type (car (cdr place))))
    (multiple-value-bind (temporaries values stores store-form access-form)
        (%get-setf-expansion (car (cdr (cdr place))) environment)
      (values temporaries values stores
              (cond ((and stores (null (cdr stores)))
                     `(let ((,(car stores) (the ,type ,(car stores)))) ,store-form))
                    (t `(multiple-value-bind ,stores (the ,type (values ,@stores))
                          ,store-form)))
              `(the ,type ,access-form)))))

(defun %get-setf-expansion (place &optional environment)
  "Return the five values of the setf expansion of PLACE in ENVIRONMENT: the
temporary variables, their value forms, the store variables, the storing form,
and the accessing form. GET-SETF-EXPANSION, defined in symbols.lisp, calls it;
this name serves the host too, which must not redefine its own."
  (cond ((symbolp place)
         (multiple-value-bind (expansion expandedp) (macroexpand-1 place environment)
           (cond (expandedp (%get-setf-expansion expansion environment))
                 (t (let ((store (gensym "NEW")))
                      (values '() '() (list store) `(setq ,place ,store) place))))))
        ((not (and (consp place) (symbolp (car place))))
         (error "~S is not a place." place))
        ((eq (car place) 'values) (%values-expansion place environment))
        ((eq (car place) 'the) (%the-expansion place environment))
        ((get (car place) 'setf-expander)
         (funcall (get (car place) 'setf-expander) place environment))
        (t (multiple-value-bind (expansion expandedp) (macroexpand-1 place environment)
             (cond (expandedp (%get-setf-expansion expansion environment))
                   (t (%function-expansion place)))))))

(defun %bindings (temporaries values)
  (mapcar 'list temporaries values))

(defun %store (stores value store-form)
  "Return a form that binds STORES to the values of VALUE around STORE-FORM."
  (cond ((null stores) `(progn ,value ,store-form))
        ((null (cdr stores)) `(let ((,(car stores) ,value)) ,store-form))
        (t `(multiple-value-bind ,stores ,value ,store-form))))

(defun %setf-1 (place value environment)
  (cond ((symbolp place) `(setq ,place ,value))
        (t (multiple-value-bind (temporaries values stores store-form)
               (%get-setf-expansion place environment)
             `(let* ,(%bindings temporaries values)
                ,(%store stores value store-form))))))

(defun %pairs (arguments)
  "Return ARGUMENTS, a list of alternating places and values, as a list of pairs."
  (let ((pairs '()))
    (loop
      (when (null arguments)
        (return (reverse pairs)))
      (when (null (cdr arguments))
        (error "Odd number of arguments to SETF: ~S" arguments))
      (push (list (car arguments) (car (cdr arguments))) pairs)
      (setq arguments (cdr (cdr arguments))))))

;;;; Macros

(defmacro setf (&rest arguments &environment environment)
  "Store each value in its place, in order, and return the last value."
  (let ((pairs (%pairs arguments)))
    (cond ((null pairs) nil)
          ((null (cdr pairs)) (%setf-1 (car (car pairs)) (car (cdr (car pairs))) environment))
          (t `(progn ,@(mapcar (lambda (pair) (%setf-1 (car pair) (car (cdr pair)) environment))
                               pairs))))))

(defun %psetf (pairs environment stores)
  (cond ((null pairs) `(progn ,@stores nil))
        (t (multiple-value-bind (temporaries values store-variables store-form)
               (%get-setf-expansion (car (car pairs)) environment)
             `(let* ,(%bindings temporaries values)
                (multiple-value-bind ,store-variables ,(car (cdr (car pairs)))
                  ,(%psetf (cdr pairs) environment (append stores (list store-form)))))))))

(defmacro psetf (&rest arguments &environment environment)
  "Store the values in the places in parallel, and return NIL."
  (%psetf (%pairs arguments) environment '()))

(defun %expansions (places environment)
  "Return the setf expansions of PLACES, each a list of its five values."
  (mapcar (lambda (place) (multiple-value-list (%get-setf-expansion place environment)))
          places))

(defun %shift (expansions value)
  "Return a form that stores, in each expansion's place, the access form of the
next one, and in the last one VALUE."
  (cond ((null expansions) nil)
        (t (let ((expansion (car expansions))
                 (next (cond ((cdr expansions) (car (cdr (cdr (cdr (cdr (car (cdr expansions))))))))
                             (t value))))
             `(multiple-value-bind ,(car (cdr (cdr expansion))) ,next
                ,(%shift (cdr expansions) value)
                ,(car (cdr (cdr (cdr expansion)))))))))

(defun %all-bindings (expansions)
  (let ((bindings '()))
    (dolist (expansion expansions bindings)
      (setq bindings (append bindings (%bindings (car expansion) (car (cdr expansion))))))))

(defmacro shiftf (&rest arguments &environment environment)
  "Shift the values of the places left by one, storing the last argument in the
last place, and return the old value of the first place."
  (let* ((places (butlast arguments))
         (expansions (%expansions places environment)))
    `(let* ,(%all-bindings expansions)
       (multiple-value-prog1 ,(car (cdr (cdr (cdr (cdr (car expansions))))))
         ,(%shift expansions (car (last arguments)))))))

(defmacro rotatef (&rest places &environment environment)
  "Rotate the values of the places left by one, and return NIL."
  (let ((expansions (%expansions places environment)))
    (cond ((null (cdr places)) `(let* ,(%all-bindings expansions) nil))
          (t `(let* ,(%all-bindings expansions)
                ,(%shift expansions (car (cdr (cdr (cdr (cdr (car expansions)))))))
                nil)))))

(defun %constant-form-p (form)
  "True if evaluating FORM has no effect and always gives the same value."
  (or (and (atom form) (not (symbolp form)))
      (keywordp form)
      (member form '(t nil))
      (and (consp form) (eq (car form) 'quote))))

(defun %modify (place environment arguments function)
  "Return a form that evaluates the subforms of PLACE and then the forms
ARGUMENTS, reads PLACE, stores in it the value of the form that FUNCTION makes
from the place's access form and forms for the values of ARGUMENTS, and returns
that value. This is the order of section 5.1.3 of the standard."
  (let* ((variables (mapcar (lambda (argument)
                              (cond ((%constant-form-p argument) argument)
                                    (t (gensym "ARGUMENT"))))
                            arguments))
         (bindings (mapcan (lambda (variable argument)
                             (cond ((eq variable argument) '())
                                   (t (list (list variable argument)))))
                           variables arguments)))
    (multiple-value-bind (temporaries values stores store-form access-form)
        (%get-setf-expansion place environment)
      `(let* (,@(%bindings temporaries values)
              ,@bindings
              (,(car stores) ,(funcall function access-form variables)))
         ,store-form))))

(defmacro incf (place &optional (delta 1) &environment environment)
  "Add DELTA to the value of PLACE, and return the sum."
  (%modify place environment (list delta)
           (lambda (access arguments) `(+ ,access ,(car arguments)))))

(defmacro decf (place &optional (delta 1) &environment environment)
  "Subtract DELTA from the value of PLACE, and return the difference."
  (%modify place environment (list delta)
           (lambda (access arguments) `(- ,access ,(car arguments)))))

(defmacro push (item place &environment environment)
  "Add ITEM to the front of the list in PLACE, and return the new list."
  (let ((value (gensym "ITEM")))
    `(let ((,value ,item))
       ,(%modify place environment '()
                 (lambda (access arguments)
                   (declare (ignore arguments))
                   `(cons ,value ,access))))))

(defmacro pushnew (item place &rest options &environment environment)
  "Add ITEM to the front of the list in PLACE unless it is already a member,
compared with the :key, :test, and :test-not of OPTIONS."
  (let ((value (gensym "ITEM")))
    `(let ((,value ,item))
       ,(%modify place environment options
                 (lambda (access arguments) `(adjoin ,value ,access ,@arguments))))))

(defmacro pop (place &environment environment)
  "Remove the first element of the list in PLACE, and return it."
  (let ((list (gensym "LIST")))
    (multiple-value-bind (temporaries values stores store-form access-form)
        (%get-setf-expansion place environment)
      `(let* (,@(%bindings temporaries values)
              (,list ,access-form)
              (,(car stores) (cdr ,list)))
         ,store-form
         (car ,list)))))

(defmacro remf (place indicator &environment environment)
  "Remove the property INDICATOR from the property list in PLACE, and return
true if it was there."
  (multiple-value-bind (temporaries values stores store-form access-form)
      (%get-setf-expansion place environment)
    (let ((removed (gensym "REMOVED"))
          (key (gensym "INDICATOR")))
      `(let* (,@(%bindings temporaries values)
              (,key ,indicator))
         (multiple-value-bind (,(car stores) ,removed) (%remf ,access-form ,key)
           ,store-form
           ,removed)))))

(defun %modify-macro-lambda-list (lambda-list)
  "Return LAMBDA-LIST, that of a modify macro, with the initforms of its
optional parameters quoted, so that a macro gets each as a form, which is
evaluated where the macro is used."
  (let ((optional nil))
    (mapcar (lambda (item)
              (cond ((member item lambda-list-keywords)
                     (setq optional (eq item '&optional))
                     item)
                    ((and optional (consp item) (cdr item))
                     (list* (car item) (list 'quote (car (cdr item))) (cdr (cdr item))))
                    (t item)))
            lambda-list)))

(defmacro define-modify-macro (name lambda-list function &optional documentation)
  "Define NAME as a macro that stores in a place the result of FUNCTION on the
place's value and the arguments of LAMBDA-LIST."
  (let ((place (gensym "PLACE"))
        (environment (gensym "ENVIRONMENT"))
        (arguments '())
        (rest nil))
    (do ((tail lambda-list (cdr tail)))
        ((null tail))
      (cond ((member (car tail) '(&optional)) nil)
            ((member (car tail) '(&rest &body))
             (setq rest (car (cdr tail)))
             (return))
            (t (push (cond ((consp (car tail)) (car (car tail))) (t (car tail))) arguments))))
    `(defmacro ,name (,place ,@(%modify-macro-lambda-list lambda-list) &environment ,environment)
       ,@(and documentation (list documentation))
       (%modify ,place ,environment (list* ,@(reverse arguments) ,rest)
                (lambda (access arguments)
                  (list* ',function access arguments))))))

(defun %defsetf-expansion (place store-count function)
  "Return the setf expansion of PLACE for a long-form DEFSETF whose FUNCTION
makes the storing form from STORE-COUNT store variables and the arguments of
the place: temporaries that hold their values, except that keywords, which
name keyword parameters, are passed as they are."
  (let* ((temporaries '())
         (values '())
         (parameters (mapcar (lambda (argument)
                               (cond ((keywordp argument) argument)
                                     (t (let ((temporary (gensym "ARG")))
                                          (push temporary temporaries)
                                          (push argument values)
                                          temporary))))
                             (cdr place)))
         (stores (let ((stores '()))
                   (dotimes (i store-count stores)
                     (push (gensym "NEW") stores)))))
    (values (reverse temporaries) (reverse values) stores
            (apply function (append stores parameters))
            (cons (car place) parameters))))

(defun %quote-defaults (lambda-list)
  "Return LAMBDA-LIST with the default of each optional and key parameter quoted,
since a long-form DEFSETF binds its parameters to forms."
  (let ((state ':required))
    (mapcar (lambda (item)
              (cond ((member item lambda-list-keywords)
                     (setq state item)
                     item)
                    ((and (member state '(&optional &key)) (consp item) (cdr item))
                     (list* (car item) (list 'quote (car (cdr item))) (cdr (cdr item))))
                    (t item)))
            lambda-list)))

(defun %without-environment (lambda-list)
  "Return LAMBDA-LIST without &environment and its variable, and that variable."
  (let ((result '())
        (environment nil))
    (do ((tail lambda-list (cdr tail)))
        ((atom tail) (values (nreconc result tail) environment))
      (cond ((eq (car tail) '&environment)
             (setq environment (car (cdr tail))
                   tail (cdr tail)))
            (t (push (car tail) result))))))

(defmacro defsetf (access &rest arguments &environment env)
  "Define the setf expander of ACCESS. In the short form, (defsetf access update),
(setf (access args...) new) calls (update args... new). In the long form,
(defsetf access lambda-list (store...) . body), BODY computes the storing form
from the store variables and the parameters of LAMBDA-LIST, which are bound to
the temporaries that hold the arguments, in a block named ACCESS. Either form
may have a docstring, which becomes the SETF documentation of ACCESS."
  (let ((short-p (and arguments (symbolp (car arguments)))))
    (multiple-value-bind (definition documentation)
        (cond (short-p
               (values `(%define-setf-expander ',access (%simple-expander ',(car arguments))
                                               t ,@(source-location-arguments env))
                       (car (cdr arguments))))
              (t (multiple-value-bind (lambda-list environment) (%without-environment (car arguments))
                   (multiple-value-bind (declarations forms documentation)
                       (parse-body (cdr (cdr arguments)) t)
                     (let ((place (gensym "PLACE"))
                           (environment (or environment (gensym "ENVIRONMENT"))))
                       (values
                        `(%define-setf-expander
                          ',access
                          (lambda (,place ,environment)
                            (declare (ignorable ,environment))
                            (%defsetf-expansion ,place ,(length (car (cdr arguments)))
                                                (lambda (,@(car (cdr arguments))
                                                         ,@(%quote-defaults lambda-list))
                                                  ,@declarations
                                                  (block ,access ,@forms)))))
                        documentation))))))
      `(progn
         (eval-when (:compile-toplevel :load-toplevel :execute)
           ,definition)
         ,@(cond (documentation `((%set-documentation ',access 'setf ,documentation))))
         ',access))))

(defmacro define-setf-expander (access lambda-list &body body)
  "Define the setf expander of ACCESS: BODY, with the parameters of the macro
lambda list LAMBDA-LIST bound to the parts of the place, returns the five values
of the expansion."
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (%define-setf-expander ',access ,(macro-expander access lambda-list body))))

;;;; Runtime support

(defun setf-expander (symbol)
  "Return the setf expander of SYMBOL, or NIL."
  (and (symbolp symbol) (get symbol 'setf-expander)))

(defun %define-setf-expander (name expander &optional generated-p source-file source-position)
  "Make EXPANDER the setf expander of NAME, and return NAME."
  (check-package-lock "Defining the setf expander of" name)
  (setf (get name 'setf-expander) expander)
  (when generated-p
    (%set-object-source expander source-file source-position t))
  name)

(defmacro %install-setf-expander (name expander &environment env)
  "Install a generated setf EXPANDER for NAME with this form's source location."
  `(%define-setf-expander ,name ,expander t ,@(source-location-arguments env)))

(defun remove-setf-expander (symbol)
  "Remove the setf expander of SYMBOL, which only the compiler uses, and return
SYMBOL."
  (remprop symbol 'setf-expander)
  symbol)

(defun %simple-expander (store)
  "Return the setf expander of a place (accessor args...) stored by calling
STORE with the arguments and the new value."
  (lambda (place environment)
    (declare (ignore environment))
    (%defsetf-expansion place 1 (lambda (new &rest arguments)
                                  (append (list store) arguments (list new))))))

(defun %function-cell (name)
  "Return the object that a call of the function NAME goes through: NAME itself
if it is a symbol, and for (setf symbol), the function cell kept as the
property SETF-FUNCTION-CELL of the symbol, which is made if needed."
  (cond ((symbolp name) name)
        ((get (car (cdr name)) 'setf-function-cell))
        (t (let ((cell (%allocate ':function-cell 0)))
             (%object-set cell ':function-cell ':name (list 'setf (car (cdr name))))
             (%object-set cell ':function-cell ':function (vm-root undefined-function))
             (setf (get (car (cdr name)) 'setf-function-cell) cell)
             cell))))

(defun %putf (plist indicator value)
  "Return PLIST with the property INDICATOR set to VALUE, changing it in place if
it has the property."
  (do ((tail plist (cdr (cdr tail))))
      ((atom tail) (list* indicator value plist))
    (when (eq (car tail) indicator)
      (rplaca (cdr tail) value)
      (return plist))))

(defun %remf (plist indicator)
  "Return PLIST without the property INDICATOR, which is removed destructively,
and whether it was there."
  (do ((tail plist (cdr (cdr tail)))
       (previous nil tail))
      ((atom tail) (values plist nil))
    (when (eq (car tail) indicator)
      (cond (previous (rplacd (cdr previous) (cdr (cdr tail)))
                      (return (values plist t)))
            (t (return (values (cdr (cdr tail)) t)))))))

(defun %set-car (cons value)
  (rplaca cons value)
  value)

(defun %set-cdr (cons value)
  (rplacd cons value)
  value)

(defun %set-nth (n list value)
  (rplaca (nthcdr n list) value)
  value)

;;;; The expanders of early places

(defun %cxr-expander (store accessors)
  "Return the setf expander of a place (cxr list): its value form applies
ACCESSORS, innermost last, to the list, and STORE, %set-car or %set-cdr,
stores in the result."
  (lambda (place environment)
    (declare (ignore environment))
    (let ((object (gensym "OBJECT"))
          (new (gensym "NEW"))
          (form (car (cdr place))))
      (dolist (accessor (reverse accessors))
        (setq form (list accessor form)))
      (values (list object) (list form) (list new)
              (list store object new)
              (list (cond ((eq store '%set-car) 'car) (t 'cdr)) object)))))

(dolist (entry '((car %set-car) (cdr %set-cdr) (first %set-car) (rest %set-cdr)
                 (caar %set-car car) (cadr %set-car cdr) (cdar %set-cdr car)
                 (cddr %set-cdr cdr) (caaar %set-car car car) (caadr %set-car car cdr)
                 (cadar %set-car cdr car) (caddr %set-car cdr cdr) (cdaar %set-cdr car car)
                 (cdadr %set-cdr car cdr) (cddar %set-cdr cdr car) (cdddr %set-cdr cdr cdr)
                 (caaaar %set-car car car car) (caaadr %set-car car car cdr)
                 (caadar %set-car car cdr car) (caaddr %set-car car cdr cdr)
                 (cadaar %set-car cdr car car) (cadadr %set-car cdr car cdr)
                 (caddar %set-car cdr cdr car) (cadddr %set-car cdr cdr cdr)
                 (cdaaar %set-cdr car car car) (cdaadr %set-cdr car car cdr)
                 (cdadar %set-cdr car cdr car) (cdaddr %set-cdr car cdr cdr)
                 (cddaar %set-cdr cdr car car) (cddadr %set-cdr cdr car cdr)
                 (cdddar %set-cdr cdr cdr car) (cddddr %set-cdr cdr cdr cdr)
                 (second %set-car cdr) (third %set-car cdr cdr) (fourth %set-car cdr cdr cdr)))
  (%install-setf-expander (car entry) (%cxr-expander (car (cdr entry)) (cdr (cdr entry)))))

(defun %nth-expander (n)
  "Return the setf expander of a place (accessor list) that is element N."
  (lambda (place environment)
    (declare (ignore environment))
    (let ((list (gensym "LIST"))
          (new (gensym "NEW")))
      (values (list list) (cdr place) (list new)
              `(%set-nth ,n ,list ,new)
              `(nth ,n ,list)))))

(let ((n 4))
  (dolist (name '(fifth sixth seventh eighth ninth tenth))
    (%install-setf-expander name (%nth-expander n))
    (setq n (+ n 1))))

(%define-setf-expander
 'nth
 (lambda (place environment)
   (declare (ignore environment))
   (let ((n (gensym "N"))
         (list (gensym "LIST"))
         (new (gensym "NEW")))
     (values (list n list) (cdr place) (list new) `(%set-nth ,n ,list ,new) `(nth ,n ,list)))))

(%install-setf-expander 'svref (%simple-expander '%set-svref))
;; An element of a vector, with one subscript, is stored by one instruction.
(let ((one-subscript (%simple-expander '%set-aref1)))
  (%define-setf-expander 'aref (lambda (place environment)
                                 (cond ((and (consp (cdr (cdr place))) (null (cdr (cdr (cdr place)))))
                                        (funcall one-subscript place environment))
                                       (t (%function-expansion place))))))
(%define-setf-expander 'get (lambda (place environment)
                              (declare (ignore environment))
                              (let ((symbol (gensym "SYMBOL"))
                                    (indicator (gensym "INDICATOR"))
                                    (default (gensym "DEFAULT"))
                                    (new (gensym "NEW")))
                                (values (list symbol indicator default)
                                        (list (car (cdr place)) (car (cdr (cdr place)))
                                              (car (cdr (cdr (cdr place)))))
                                        (list new)
                                        `(%set-property ,symbol ,indicator ,new)
                                        `(get ,symbol ,indicator ,default)))))

(%define-setf-expander
 'getf
 (lambda (place environment)
   (let ((plist-place (car (cdr place)))
         (indicator (gensym "INDICATOR"))
         (default (gensym "DEFAULT"))
         (new (gensym "NEW")))
     (multiple-value-bind (temporaries values stores store-form access-form)
         (%get-setf-expansion plist-place environment)
       (values (append temporaries (list indicator default))
               (append values (list (car (cdr (cdr place))) (car (cdr (cdr (cdr place))))))
               (list new)
               `(let ((,(car stores) (%putf ,access-form ,indicator ,new)))
                  ,store-form
                  ,new)
               `(getf ,access-form ,indicator ,default))))))

(defun %byte-expander (access store)
  "Return the setf expander of a place (ACCESS bytespec place), such as LDB,
whose new value STORE, such as DPB, puts into the integer in the inner place."
  (lambda (place environment)
    (let ((bytespec (gensym "BYTESPEC"))
          (new (gensym "NEW")))
      (multiple-value-bind (temporaries values stores store-form access-form)
          (%get-setf-expansion (car (cdr (cdr place))) environment)
        (values (cons bytespec temporaries)
                (cons (car (cdr place)) values)
                (list new)
                `(let ((,(car stores) (,store ,new ,bytespec ,access-form)))
                   ,store-form
                   ,new)
                `(,access ,bytespec ,access-form))))))

(%install-setf-expander 'ldb (%byte-expander 'ldb 'dpb))
(%install-setf-expander 'mask-field (%byte-expander 'mask-field 'deposit-field))

;;; (setf (apply #'name args...) new) calls the function (setf name) with the
;;; new value and the arguments, as for AREF, BIT, and SBIT (CLHS 5.1.2.5).
(%define-setf-expander
 'apply
 (lambda (place environment)
   (declare (ignore environment))
   (let ((function (car (cdr place)))
         (arguments (mapcar (lambda (argument)
                              (declare (ignore argument))
                              (gensym "ARGUMENT"))
                            (cdr (cdr place))))
         (new (gensym "NEW")))
     (unless (and (consp function) (eq (car function) 'function)
                  (consp (cdr function)) (symbolp (car (cdr function))))
       (error "SETF of APPLY needs a function written #'name, not ~S." function))
     (let ((name (car (cdr function))))
       (values arguments (cdr (cdr place)) (list new)
               `(apply (function (setf ,name)) ,new ,@arguments)
               `(apply (function ,name) ,@arguments))))))
