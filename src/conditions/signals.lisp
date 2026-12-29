(defpackage #:miser-internal/conditions/signals
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/conditions/types
                #:coerce-to-condition #:condition-type-p #:condition-of-type-p)
  ;; The macros of restarts.lisp expand code here.
  (:import-from #:miser-internal/conditions/restarts)
  (:export
   #:*handler-clusters*
   #:*warning-observers*
   #:read-evaluated-form
   #:%read-values)
  (:documentation
   "Signaling (section 9.1.4.1 of the standard): HANDLER-BIND and HANDLER-CASE,
which establish handlers; SIGNAL, ERROR, CERROR, and WARN; and CHECK-TYPE,
ASSERT, CCASE, and CTYPECASE, which signal correctable errors.

The active handlers are a list of clusters, innermost first, in the special
variable *HANDLER-CLUSTERS*; a cluster is the list of (type . handler) of one
HANDLER-BIND. A handler runs with only the clusters outside its own active."))

(in-package #:miser-internal/conditions/signals)

;;;; Handlers

(defvar *handler-clusters* '()
  "The active handlers, as a list of clusters, innermost first; a cluster is a
list of (type . handler).")

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %simple-handler-lambda-p (form)
    "True if FORM is a direct (lambda (arg) ...) or #'(lambda (arg) ...) that
takes one required parameter, so calling it with a condition cannot trap on
argument count or keywords."
    (let ((fn (cond ((and (consp form) (eq (car form) 'function)
                          (consp (cdr form)) (null (cddr form)))
                     (cadr form))
                    (t form))))
      (and (consp fn) (eq (car fn) 'lambda) (consp (cdr fn))
           (let ((ll (cadr fn)))
             (and (consp ll) (null (cdr ll))
                  (let ((param (car ll)))
                    (and (symbolp param) param (not (eq param t)) (not (keywordp param))
                         (not (member param lambda-list-keywords))))))))))

(defmacro handler-bind (bindings &body forms)
  "Evaluate FORMS with the handlers of BINDINGS, each (type handler), active:
signaling a condition of the type calls the function that the form HANDLER
returned when HANDLER-BIND was entered."
  (let ((temps '())
        (dx-temps '())
        (pairs '()))
    (dolist (binding bindings)
      (let ((type (car binding))
            (handler (car (cdr binding)))
            (temp (gensym "HANDLER")))
        (push (list temp handler) temps)
        (when (%simple-handler-lambda-p handler)
          (push temp dx-temps))
        (push `(cons ',type ,temp) pairs)))
    `(let ,(nreverse temps)
       ,@(when dx-temps `((declare (%trusted-dynamic-extent ,@(nreverse dx-temps)))))
       (let ((*handler-clusters* (cons (list ,@(nreverse pairs)) *handler-clusters*)))
         (declare (%trusted-dynamic-extent *handler-clusters*))
         ,@forms))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %clause-form (clause condition)
    "Return the form that runs the HANDLER-CASE CLAUSE with the variable
CONDITION holding the condition."
    (let ((variables (car (cdr clause))))
      (cond (variables `(let ((,(car variables) ,condition)) ,@(cdr (cdr clause))))
            (t `(locally ,@(cdr (cdr clause)))))))

  (defun %handler-case (form clauses)
    "Return the expansion of HANDLER-CASE for FORM and CLAUSES without :NO-ERROR."
    (let ((block (gensym "HANDLER-CASE"))
          (condition (gensym "CONDITION"))
          (argument (gensym "ARGUMENT"))
          (tags (mapcar (lambda (clause) (declare (ignore clause)) (gensym "CLAUSE")) clauses)))
      `(block ,block
         (let ((,condition nil))
           (declare (ignorable ,condition))
           (tagbody
              (return-from ,block
                (handler-bind ,(mapcar (lambda (clause tag)
                                         `(,(car clause) (lambda (,argument)
                                                           (setq ,condition ,argument)
                                                           (go ,tag))))
                                       clauses tags)
                  ,form))
              ,@(mapcan (lambda (clause tag)
                          (list tag `(return-from ,block ,(%clause-form clause condition))))
                        clauses tags)))))))

(defmacro handler-case (form &rest clauses)
  "Evaluate FORM with a handler for each of CLAUSES, (type ([variable])
declaration* form*), active. Signaling a condition of a clause's type returns
the values of its forms, with VARIABLE bound to the condition. A clause
(:no-error lambda-list form*) receives the values of FORM if it returns."
  (let ((no-error (assoc ':no-error clauses))
        (clauses (remove ':no-error clauses :key 'car)))
    (cond (no-error
           (let ((error-return (gensym "ERROR-RETURN"))
                 (normal-return (gensym "NORMAL-RETURN")))
             `(block ,error-return
                (multiple-value-call (lambda ,@(cdr no-error))
                  (block ,normal-return
                    (return-from ,error-return
                      ,(%handler-case `(return-from ,normal-return ,form) clauses)))))))
          (t (%handler-case form clauses)))))

(defmacro ignore-errors (&body forms)
  "Return the values of FORMS, or NIL and the condition if they signal an error."
  (let ((condition (gensym "CONDITION")))
    `(handler-case (progn ,@forms)
       (error (,condition) (values nil ,condition)))))

;;;; Signaling

(defvar *break-on-signals* nil
  "A type: SIGNAL enters the debugger before it signals a condition of this type.")

(defun %signal (condition)
  "Signal CONDITION: call each active handler that applies to it, innermost
cluster first and in order within a cluster, with only the clusters outside
its own active. Return NIL if they all decline. The description of
HANDLER-BIND, which the ANSI tests follow, says that the search continues
after a handler declines, though section 9.1.4 of the standard says that the
other handlers of its HANDLER-BIND are then not considered."
  ;; TYPEP can signal an error, for a type that is not defined or from a
  ;; SATISFIES predicate. If the test that called it were still active, the
  ;; error would come back to that test, without end. So *BREAK-ON-SIGNALS* is
  ;; NIL while its type is tested, and TYPEP tests the type of a handler as
  ;; the handler runs, with only the outer clusters active.
  (let ((type *break-on-signals*))
    (when type
      (let ((*break-on-signals* nil))
        (when (typep condition type)
          (break "~A~%BREAK was entered because of *BREAK-ON-SIGNALS*." condition)))))
  (do ((clusters *handler-clusters* (cdr clusters)))
      ((null clusters) nil)
    (dolist (binding (car clusters))
      (when (let ((type (car binding)))
              ;; The name of a condition type, as nearly every handler has, is
              ;; tested without TYPEP and cannot signal, so it is tested
              ;; without the binding. MISER-FIBER relies on that: it defers
              ;; interrupts while the outer clusters of its own handler, of
              ;; SERIOUS-CONDITION, are the active ones.
              (cond ((and (symbolp type) (condition-type-p type))
                     (condition-of-type-p condition type))
                    (t (let ((*handler-clusters* (cdr clusters)))
                         (typep condition type)))))
        (let ((*handler-clusters* (cdr clusters)))
          (funcall (cdr binding) condition))))))

(defvar *warning-observers* '()
  "Functions invoked by SIGNAL with each warning condition when all handlers
decline without transferring control (such as via MUFFLE-WARNING).")

(defun signal (datum &rest arguments)
  "Signal the condition that DATUM and ARGUMENTS designate, of default type
SIMPLE-CONDITION, and return NIL if no handler transfers control."
  (let ((condition (coerce-to-condition datum arguments 'simple-condition 'signal)))
    (%signal condition)
    (when (and *warning-observers* (condition-of-type-p condition 'warning))
      (dolist (observer *warning-observers*)
        (funcall observer condition)))
    nil))

(defun error (datum &rest arguments)
  "Signal the condition that DATUM and ARGUMENTS designate, of default type
SIMPLE-ERROR, and invoke the debugger if no handler transfers control."
  (let ((condition (coerce-to-condition datum arguments 'simple-error 'error)))
    (%signal condition)
    (invoke-debugger condition)))

(defun cerror (continue-format-control datum &rest arguments)
  "Signal an error as ERROR does, with a CONTINUE restart, which
CONTINUE-FORMAT-CONTROL and ARGUMENTS report, that returns NIL from CERROR."
  (let ((condition (coerce-to-condition datum arguments 'simple-error 'cerror)))
    (restart-case (error condition)
      (continue ()
        :report (lambda (stream) (apply 'format stream continue-format-control arguments))
        nil))))

(defun warn (datum &rest arguments)
  "Signal the warning that DATUM and ARGUMENTS designate, of default type
SIMPLE-WARNING, with a MUFFLE-WARNING restart that returns NIL from WARN. If
no handler transfers control, report the warning on *ERROR-OUTPUT* with the
prefix STYLE-WARNING: for style warnings and WARNING: otherwise. Return NIL."
  (let ((condition (coerce-to-condition datum arguments 'simple-warning 'warn)))
    (unless (condition-of-type-p condition 'warning)
      (error 'simple-type-error :datum condition :expected-type 'warning
                                :format-control "WARN was given ~S, which is not a warning."
                                :format-arguments (list condition)))
    (restart-case (signal condition)
      (muffle-warning ()
        :report "Ignore the warning."
        (return-from warn nil)))
    (format *error-output* "~&~A: ~A~%"
            (if (condition-of-type-p condition 'style-warning) "STYLE-WARNING" "WARNING")
            condition)
    nil))

;;;; Correctable errors

(defun %read-values (prompt)
  "Show PROMPT on *QUERY-IO*, read a form from it, and return a list of the form's
values."
  (format *query-io* "~&~A" prompt)
  (finish-output *query-io*)
  (multiple-value-list (eval (read *query-io*))))

(defun read-evaluated-form (&optional (prompt "Type a form to evaluate: "))
  "Show PROMPT on *QUERY-IO*, read a form from it, and return a list of the
form's value, as the :INTERACTIVE function of a restart."
  (list (car (%read-values prompt))))

(defun %store-value-error (place value type description)
  "Signal an error because VALUE, the value of PLACE, is not of TYPE, which the
string DESCRIPTION describes unless it is NIL. Return the new value that its
STORE-VALUE restart receives."
  (restart-case (error 'simple-type-error :datum value :expected-type type
                       :format-control (if description
                                           "The value of ~S is ~S, which is not ~A."
                                           "The value of ~S is ~S, which is not of type ~S.")
                       :format-arguments (list place value (or description type)))
    (store-value (new)
      :report (lambda (stream) (format stream "Supply a new value for ~S." place))
      :interactive read-evaluated-form
      new)))

(defun %assert-error (test-form places datum &rest arguments)
  "Signal the error of a failed ASSERT of TEST-FORM, which DATUM and ARGUMENTS
designate unless DATUM is NIL. Return a list of the lists of new values of
PLACES that its CONTINUE restart receives, which are none unless it is invoked
interactively."
  (let ((condition (cond (datum (coerce-to-condition datum arguments 'simple-error 'error))
                         (t (make-condition 'simple-error
                                            ':format-control "The assertion ~S failed."
                                            ':format-arguments (list test-form))))))
    (restart-case (error condition)
      (continue (&rest values)
        :report (lambda (stream)
                  (write-string "Retry the assertion" stream)
                  (when places
                    (write-string " with new values for " stream)
                    (loop :for (place . more) :on places
                          :do (prin1 place stream)
                              (when more (write-string ", " stream))))
                  (write-char #\. stream))
        :interactive (lambda ()
                       (mapcar (lambda (place) (%read-values (format nil "New value for ~S: " place)))
                               places))
        values))))

(defmacro check-type (place type &optional type-string)
  "Signal a correctable TYPE-ERROR if the value of PLACE is not of TYPE, which
TYPE-STRING, if given, describes. Its STORE-VALUE restart stores a new value
in PLACE, which is checked in turn. Return NIL."
  (let ((value (gensym "VALUE"))
        (top (gensym "TOP")))
    `(let ((,value ,place))
       (tagbody
          ,top
          (unless (typep ,value ',type)
            (setq ,value (%store-value-error ',place ,value ',type ,type-string))
            (setf ,place ,value)
            (go ,top))))))

(defmacro assert (test-form &optional places datum &rest arguments)
  "Signal a correctable error, which DATUM and ARGUMENTS designate, until
TEST-FORM is true. Invoking its CONTINUE restart interactively stores new
values in PLACES. Return NIL."
  (let ((values (gensym "VALUES"))
        (top (gensym "TOP"))
        (index -1))
    `(tagbody
        ,top
        (unless ,test-form
          ,(cond ((null places) `(%assert-error ',test-form '() ,datum ,@arguments))
                 (t `(let ((,values (%assert-error ',test-form ',places ,datum ,@arguments)))
                       (when ,values
                         (setf ,@(mapcan (lambda (place)
                                           (setq index (+ index 1))
                                           (list place `(values-list (nth ,index ,values))))
                                         places))))))
          (go ,top)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %correctable-case (operator keyplace clauses expected-type)
    "Return the expansion of CCASE or CTYPECASE, whose OPERATOR is CASE or
TYPECASE, for KEYPLACE and CLAUSES, whose keys or types make EXPECTED-TYPE.
The new value that the STORE-VALUE restart stores is the next key."
    (let ((key (gensym "KEY"))
          (block (gensym "BLOCK"))
          (top (gensym "TOP")))
      `(let ((,key ,keyplace))
         (block ,block
           (tagbody
              ,top
              (return-from ,block
                (,operator ,key
                  ,@clauses
                  (otherwise
                   (setq ,key (%store-value-error ',keyplace ,key ',expected-type nil))
                   (setf ,keyplace ,key)
                   (go ,top))))))))))

(defmacro ccase (keyplace &rest clauses)
  "Evaluate the forms of the first of CLAUSES whose keys include the value of
KEYPLACE. If there is none, signal a correctable TYPE-ERROR, whose STORE-VALUE
restart stores a new value in KEYPLACE, and try again."
  (let ((clauses (mapcar (lambda (clause)
                           (cons (cond ((listp (car clause)) (car clause))
                                       (t (list (car clause))))
                                 (cdr clause)))
                         clauses)))
    (%correctable-case 'case keyplace clauses
                       `(member ,@(mapcan (lambda (clause) (copy-list (car clause))) clauses)))))

(defmacro ctypecase (keyplace &rest clauses)
  "Evaluate the forms of the first of CLAUSES whose type the value of KEYPLACE is
of. If there is none, signal a correctable TYPE-ERROR, whose STORE-VALUE
restart stores a new value in KEYPLACE, and try again."
  (%correctable-case 'typecase keyplace clauses `(or ,@(mapcar 'car clauses))))
