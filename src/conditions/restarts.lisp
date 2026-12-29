(defpackage #:miser-internal/conditions/restarts
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/conditions/types #:coerce-to-condition)
  (:import-from #:miser-ext #:simple-control-error)
  (:export
   #:*restart-clusters*
   #:*condition-restarts*)
  (:documentation
   "Restarts (section 9.1.4.2 of the standard): RESTART-BIND and RESTART-CASE,
which establish them, the functions that find and invoke them, and the
standard restart functions.

The active restarts are a list of clusters, innermost first, in the special
variable *RESTART-CLUSTERS*; a cluster is the list of restarts of one
RESTART-BIND. WITH-CONDITION-RESTARTS associates restarts with a condition in
*CONDITION-RESTARTS*, as RESTART-CASE does implicitly when its form signals a
condition."))

(in-package #:miser-internal/conditions/restarts)

(defstruct (restart (:constructor %make-restart (name function report interactive test))
                    (:copier nil) (:predicate nil) (:print-object %print-restart))
  "A restart: its NAME, a symbol or NIL; the FUNCTION that INVOKE-RESTART calls;
and its REPORT, a string or a function of a stream, its INTERACTIVE function,
which returns the arguments of INVOKE-RESTART-INTERACTIVELY, and its TEST of
a condition, each NIL if it has none."
  (name nil :read-only t)
  (function nil :read-only t)
  (report nil :read-only t)
  (interactive nil :read-only t)
  (test nil :read-only t))

(defun %print-restart (restart stream)
  (let ((report (restart-report restart)))
    (cond (*print-readably* (error 'print-not-readable :object restart))
          (*print-escape* (format stream "#<RESTART ~S ~X>" (restart-name restart)
                                  (%primitive 'address restart)))
          ((stringp report) (write-string report stream))
          (report (funcall report stream))
          (t (prin1 (restart-name restart) stream)))))

(defvar *restart-clusters* '()
  "The active restarts, as a list of clusters, innermost first; a cluster is a
list of restarts.")

(defvar *condition-restarts* '()
  "A list of (condition . restarts), innermost first, that associates restarts
with conditions.")

;;;; Finding restarts

(defun %visible-p (restart condition)
  "True if RESTART is visible for CONDITION: CONDITION is NIL, or RESTART is
associated with it or with no condition, and the test of RESTART accepts
CONDITION."
  (and (or (null condition)
           (let ((associated nil))
             (dolist (entry *condition-restarts* (not associated))
               (when (member restart (cdr entry))
                 (when (eq (car entry) condition)
                   (return t))
                 (setq associated t)))))
       (or (null (restart-test restart))
           (funcall (restart-test restart) condition))))

(defun compute-restarts (&optional condition)
  "Return a list of the active restarts that are visible for CONDITION,
innermost first."
  (let ((restarts '()))
    (dolist (cluster *restart-clusters* (nreconc restarts '()))
      (dolist (restart cluster)
        (when (%visible-p restart condition)
          (push restart restarts))))))

(defun %designates-p (designator restart)
  "True if DESIGNATOR is RESTART or its name."
  (or (eq designator restart)
      (and designator (symbolp designator) (eq designator (restart-name restart)))))

(defun find-restart (identifier &optional condition)
  "Return the innermost active restart that is visible for CONDITION and is
IDENTIFIER or is named by it, or NIL."
  (dolist (cluster *restart-clusters* nil)
    (dolist (restart cluster)
      (when (and (%designates-p identifier restart) (%visible-p restart condition))
        (return-from find-restart restart)))))

(defun %active-restart (designator)
  "Return the active restart that DESIGNATOR designates: DESIGNATOR itself, or
the innermost restart named DESIGNATOR whose test accepts NIL. Signal a
CONTROL-ERROR if there is none."
  (dolist (cluster *restart-clusters*)
    (dolist (restart cluster)
      (when (cond ((eq designator restart) t)
                  ((%designates-p designator restart) (%visible-p restart nil)))
        (return-from %active-restart restart))))
  (error 'simple-control-error :format-control "The restart ~S is not active."
                               :format-arguments (list designator)))

(defun invoke-restart (restart &rest arguments)
  "Call the function of RESTART, an active restart or the name of one, with
ARGUMENTS."
  (apply (restart-function (%active-restart restart)) arguments))

(defun miser-ext:restart-interactive-p (restart)
  "Return true if RESTART supplies a function to read its arguments for
INVOKE-RESTART-INTERACTIVELY, without calling that function."
  (not (null (restart-interactive restart))))

(defun invoke-restart-interactively (restart)
  "Call the function of RESTART, an active restart or the name of one, with the
arguments that its interactive function returns, or with none."
  (let* ((restart (%active-restart restart))
         (interactive (restart-interactive restart)))
    (apply (restart-function restart) (cond (interactive (funcall interactive)) (t '())))))

;;;; Establishing restarts

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %restart-form (binding)
    "Return a form that makes the restart of the RESTART-BIND BINDING."
    (destructuring-bind (name function &key report-function interactive-function test-function)
        binding
      `(%make-restart ',name ,function ,report-function ,interactive-function ,test-function)))

  (defun %restart-clause (clause)
    "Return the name, lambda list, :REPORT, :INTERACTIVE, and :TEST values, and
body of the RESTART-CASE CLAUSE."
    (let ((body (cdr (cdr clause)))
          (report nil)
          (interactive nil)
          (test nil))
      (loop
        (unless (and (cdr body) (member (car body) '(:report :interactive :test)))
          (return))
        (case (car body)
          ((:report) (setq report (car (cdr body))))
          ((:interactive) (setq interactive (car (cdr body))))
          (otherwise (setq test (car (cdr body)))))
        (setq body (cdr (cdr body))))
      (values (car clause) (car (cdr clause)) report interactive test body)))

  (defun %function-form (designator)
    "Return a form for the function that a RESTART-CASE option names, or NIL."
    (cond ((null designator) nil)
          (t `(function ,designator))))

  (defun %restartable-form (form environment)
    "Return FORM, the form of a RESTART-CASE, or if it is a call of SIGNAL, ERROR,
CERROR, or WARN with their required arguments, possibly after macroexpansion in
ENVIRONMENT, a form that makes its condition first and associates the
restarts of the innermost cluster with it."
    (let ((expansion (macroexpand form environment))
          (condition (gensym "CONDITION")))
      (cond ((not (and (consp expansion)
                       (member (car expansion) '(signal error cerror warn))
                       (consp (nthcdr (cond ((eq (car expansion) 'cerror) 2) (t 1))
                                      expansion))))
             form)
            ((eq (car expansion) 'cerror)
             (let ((control (gensym "CONTROL"))
                   (arguments (gensym "ARGUMENTS")))
               `(let* ((,control ,(car (cdr expansion)))
                       (,condition ,(car (cdr (cdr expansion))))
                       (,arguments (list ,@(cdr (cdr (cdr expansion))))))
                  (setq ,condition (coerce-to-condition ,condition ,arguments 'simple-error 'cerror))
                  (with-condition-restarts ,condition (car *restart-clusters*)
                    (apply 'cerror ,control ,condition ,arguments)))))
            (t `(let ((,condition (coerce-to-condition
                                   ,(car (cdr expansion)) (list ,@(cdr (cdr expansion)))
                                   ',(case (car expansion)
                                       ((signal) 'simple-condition)
                                       ((error) 'simple-error)
                                       (otherwise 'simple-warning))
                                   ',(car expansion))))
                  (with-condition-restarts ,condition (car *restart-clusters*)
                    (,(car expansion) ,condition))))))))

(defmacro restart-bind (bindings &body forms)
  "Evaluate FORMS with the restarts of BINDINGS active. A binding is (name
function {key value}*), with the keys :REPORT-FUNCTION, :INTERACTIVE-FUNCTION,
and :TEST-FUNCTION."
  (let ((temps (mapcar (lambda (binding) (declare (ignore binding)) (gensym "RESTART")) bindings)))
    `(let ,(mapcar (lambda (temp binding) `(,temp ,(%restart-form binding))) temps bindings)
       (let ((*restart-clusters* (cons (list ,@temps) *restart-clusters*)))
         (declare (%trusted-dynamic-extent *restart-clusters*))
         ,@forms))))

(defmacro restart-case (restartable-form &rest clauses &environment environment)
  "Evaluate RESTARTABLE-FORM with a restart for each of CLAUSES active. A clause
is (name lambda-list {option value}* declaration* form*), with the options
:REPORT, :INTERACTIVE, and :TEST. Invoking its restart returns the values of
its forms, with its lambda list bound to the restart's arguments. If
RESTARTABLE-FORM signals a condition with SIGNAL, ERROR, CERROR, or WARN, the
restarts are associated with that condition."
  (let ((block (gensym "RESTART-CASE"))
        (arguments (gensym "ARGUMENTS"))
        (rest (gensym "REST"))
        (tags (mapcar (lambda (clause) (declare (ignore clause)) (gensym "RESTART")) clauses)))
    `(block ,block
       (let ((,arguments '()))
         (declare (ignorable ,arguments))
         (tagbody
            (return-from ,block
              (restart-bind
                  ,(mapcar (lambda (clause tag)
                             (multiple-value-bind (name lambda-list report interactive test)
                                 (%restart-clause clause)
                               (declare (ignore lambda-list))
                               `(,name (lambda (&rest ,rest)
                                         (setq ,arguments ,rest)
                                         (go ,tag))
                                       :report-function ,(cond ((stringp report) report)
                                                               (t (%function-form report)))
                                       :interactive-function ,(%function-form interactive)
                                       :test-function ,(%function-form test))))
                           clauses tags)
                ,(%restartable-form restartable-form environment)))
            ,@(mapcan (lambda (clause tag)
                        (multiple-value-bind (name lambda-list report interactive test body)
                            (%restart-clause clause)
                          (declare (ignore name report interactive test))
                          (list tag `(return-from ,block
                                       (apply (lambda ,lambda-list ,@body) ,arguments)))))
                      clauses tags))))))

(defmacro with-simple-restart ((name format-control &rest format-arguments) &body forms)
  "Evaluate FORMS with a restart NAME, which FORMAT-CONTROL and FORMAT-ARGUMENTS
report, that returns NIL and T from WITH-SIMPLE-RESTART."
  (let ((stream (gensym "STREAM")))
    `(restart-case (progn ,@forms)
       (,name ()
         :report (lambda (,stream) (format ,stream ,format-control ,@format-arguments))
         (values nil t)))))

(defmacro with-condition-restarts (condition-form restarts-form &body forms)
  "Evaluate FORMS with the restarts that RESTARTS-FORM returns associated with
the condition that CONDITION-FORM returns."
  (let ((condition (gensym "CONDITION"))
        (restarts (gensym "RESTARTS")))
    `(let ((,condition ,condition-form)
           (,restarts ,restarts-form))
       (let ((*condition-restarts* (cons (cons ,condition ,restarts) *condition-restarts*)))
         (declare (%trusted-dynamic-extent *condition-restarts*))
         ,@forms))))

;;;; The standard restart functions

(defun %invoke-visible (name condition arguments)
  "Invoke the restart NAME visible for CONDITION with ARGUMENTS, or return NIL if
there is none."
  (let ((restart (find-restart name condition)))
    (cond (restart (apply 'invoke-restart restart arguments))
          (t nil))))

(defun %invoke-required (name condition)
  "Invoke the restart NAME visible for CONDITION; signal a CONTROL-ERROR if there
is none."
  (let ((restart (find-restart name condition)))
    (unless restart
      (error 'simple-control-error :format-control "There is no active ~S restart."
                                   :format-arguments (list name)))
    (invoke-restart restart)))

(defun abort (&optional condition)
  "Invoke the innermost ABORT restart visible for CONDITION; signal a
CONTROL-ERROR if there is none."
  (%invoke-required 'abort condition))

(defun continue (&optional condition)
  "Invoke the innermost CONTINUE restart visible for CONDITION, or return NIL if
there is none."
  (%invoke-visible 'continue condition '()))

(defun muffle-warning (&optional condition)
  "Invoke the innermost MUFFLE-WARNING restart visible for CONDITION; signal a
CONTROL-ERROR if there is none."
  (%invoke-required 'muffle-warning condition))

(defun store-value (value &optional condition)
  "Invoke the innermost STORE-VALUE restart visible for CONDITION with VALUE, or
return NIL if there is none."
  (%invoke-visible 'store-value condition (list value)))

(defun use-value (value &optional condition)
  "Invoke the innermost USE-VALUE restart visible for CONDITION with VALUE, or
return NIL if there is none."
  (%invoke-visible 'use-value condition (list value)))
