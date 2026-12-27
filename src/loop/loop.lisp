(defpackage #:miser-internal/loop/loop
  (:use #:cl)
  (:import-from #:miser-ext #:simple-program-error)
  (:export #:expand-loop)
  (:documentation
   "An implementation of the LOOP grammar in CLHS chapter 6.

The expander uses only ordinary functions and lists, so it can precede
DEFSTRUCT in the bootstrap. Iteration groups become parallel assignments
inside a single TAGBODY; successive groups are sequential. No host LOOP
expansion is used to translate a target loop. Before body clauses, WHILE
and UNTIL may be interleaved with variable clauses and run in source order."))

(in-package #:miser-internal/loop/loop)

(defvar *tokens*)
(defvar *variables*)
(defvar *wrappers*)
(defvar *drivers*)
(defvar *accumulators*)
(defvar *initially*)
(defvar *finally*)
(defvar *name*)
(defvar *finish*)
(defvar *result*)
(defvar *it*)

(defun %word (object)
  (cond ((symbolp object) (symbol-name object))
        (t nil)))

(defun %word-p (object name)
  (and (symbolp object) (string= (symbol-name object) name)))

(defun %peek (name)
  (and *tokens* (%word-p (car *tokens*) name)))

(defun %take ()
  (unless *tokens*
    (error "Unexpected end of LOOP."))
  (pop *tokens*))

(defun %accept (name)
  (cond ((%peek name) (pop *tokens*) t)
        (t nil)))

(defun %expression ()
  (let ((form (%take)))
    (cond ((and *it* (%word-p form "IT")) *it*)
          (t form))))

(defun %type ()
  (cond ((%accept "OF-TYPE") (%take))
        ((and *tokens* (member (%word (car *tokens*))
                               '("FIXNUM" "FLOAT" "T" "NIL") :test 'equal))
         (%take))
        (t t)))

(defun %zero (type)
  (cond ((or (eq type t) (null type)) nil)
        ((subtypep type 'float)
         (cond ((subtypep type 'single-float) 0.0f0)
               ((subtypep type 'double-float) 0.0d0)
               ((subtypep type 'short-float) 0.0s0)
               ((subtypep type 'long-float) 0.0l0)
               (t 0.0)))
        ((subtypep type 'number) 0)
        (t nil)))

(defun %default-type-p (type)
  "True if TYPE needs no declaration or includes its implicit initial value."
  (or (eq type t) (null type) (subtypep `(eql ,(%zero type)) type)))

(defun %numeric-zero (type)
  (or (%zero type) 0))

(defun %register (variable)
  (unless (and (symbolp variable) variable
               (not (or (eq variable t) (keywordp variable))))
    (error "Not a LOOP variable: ~S." variable))
  (when (member variable *variables*)
    (error 'program-error))
  (push variable *variables*))

(defun %leaves (pattern type &optional expression)
  "Return (variable type expression) leaves, including dotted patterns."
  (cond
    ((null pattern) '())
    ((atom pattern) (list (list pattern type expression)))
    (t (append (%leaves (car pattern) (if (consp type) (car type) type)
                        `(car ,expression))
               (%leaves (cdr pattern) (if (consp type) (cdr type) type)
                        `(cdr ,expression))))))

(defun %declare-leaves (leaves &optional defaults)
  (let ((declarations '()))
    (dolist (leaf leaves)
      (unless (or (eq (second leaf) t) (null (second leaf))
                  (and (member (first leaf) defaults)
                       (not (%default-type-p (second leaf)))))
        (push `(type ,(second leaf) ,(first leaf)) declarations)))
    (nreverse declarations)))

(defun %variables (pattern type)
  (let ((leaves (%leaves pattern type)))
    (dolist (leaf leaves)
      (%register (first leaf)))
    leaves))

(defun %wrapper (operator arguments &optional declarations)
  (push (list operator arguments declarations) *wrappers*))

(defun %wrap (wrappers form)
  (dolist (wrapper wrappers form)
    (setq form `(,(first wrapper) ,(second wrapper)
                  ,@(if (third wrapper) `((declare ,@(third wrapper))) '())
                  ,form))))

(defun %parallel (pairs)
  "Evaluate PAIRS left to right, then assign their variables simultaneously."
  (let ((bindings '())
        (assignments '()))
    (dolist (pair pairs)
      (let ((value (gensym "NEXT")))
        (push (list value (second pair)) bindings)
        (push (first pair) assignments)
        (push value assignments)))
    `(let* ,(nreverse bindings)
       (setq ,@(nreverse assignments)))))

(defun %plan (bindings pairs &optional checks)
  "A driver plan: temporary BINDINGS, parallel PAIRS, then termination CHECKS."
  (list bindings pairs checks))

(defun %pattern-pairs (pattern type value)
  (mapcar (lambda (leaf)
            (list (first leaf)
                  (cond ((%default-type-p (second leaf)) (third leaf))
                        (t `(the ,(second leaf) ,(third leaf))))))
          (%leaves pattern type value)))

(defun %check (test)
  (list (gensym "CHECK") `(when ,test (go ,*finish*))))

(defun %iteration (drivers first-p)
  (let ((bindings '())
        (pairs '())
        (checks '()))
    (dolist (driver drivers)
      (let ((plan (if first-p (first driver) (second driver))))
        (setq bindings (append bindings (first plan))
              pairs (append pairs (second plan))
              checks (append checks (third plan)))))
    `(let* ,bindings
       ,@(if bindings `((declare (ignorable ,@(mapcar 'first bindings)))) '())
       ,@(if pairs (list (%parallel pairs)) '())
       ,@checks)))

(defun %arithmetic-word-p (word)
  (member word '("FROM" "UPFROM" "DOWNFROM" "TO" "UPTO" "BELOW"
                "DOWNTO" "ABOVE" "BY") :test 'equal))

(defun %arithmetic (pattern type)
  (when (consp pattern)
    (error "An arithmetic LOOP variable cannot be destructured: ~S." pattern))
  (let ((variable (or pattern (gensym "INDEX")))
        (start nil)
        (limit nil)
        (step nil)
        (direction nil)
        (bound nil)
        (setup '())
        (seen '()))
    (loop
      (unless (and *tokens* (%arithmetic-word-p (%word (car *tokens*))))
        (return))
      (let* ((word (%word (%take)))
             (class (cond ((member word '("FROM" "UPFROM" "DOWNFROM") :test 'equal) ':start)
                          ((string= word "BY") ':step)
                          (t ':limit)))
             (temp (gensym (symbol-name class))))
        (when (member class seen)
          (error "Repeated arithmetic ~A clause in LOOP." class))
        (push class seen)
        (push (list temp (%take)) setup)
        (let ((new-direction
                (cond ((member word '("DOWNFROM" "DOWNTO" "ABOVE") :test 'equal) ':down)
                      ((member word '("UPFROM" "UPTO" "BELOW") :test 'equal) ':up)
                      (t nil))))
          (when (and new-direction direction (not (eq new-direction direction)))
            (error "Conflicting arithmetic directions in LOOP."))
          (when new-direction
            (setq direction new-direction)))
        (case class
          ((:start) (setq start temp))
          ((:step) (setq step temp))
          (otherwise (setq limit temp bound word)))))
    (when (and (eq direction ':down) (null start))
      (error "A descending LOOP requires FROM or DOWNFROM."))
    (let* ((operator (if (eq direction ':down) '- '+))
           (comparison (cond ((equal bound "BELOW") '>=)
                             ((equal bound "ABOVE") '<=)
                             ((eq direction ':down) '<)
                             (t '>)))
           (next (gensym "INDEX"))
           (test (and limit `(,comparison ,variable ,limit))))
      (values
       (nreverse setup)
       (list (list variable (or start (%numeric-zero type))))
       '()
       (list
        (%plan (if test (list (%check test)) '()) '())
        (%plan `((,next (,operator ,variable ,(or step 1))))
               (list (list variable next))
               (if test (list `(when ,test (go ,*finish*))) '())))))))

(defun %list-driver (pattern type on-p)
  (let* ((source (%take))
         (cursor (gensym "LIST"))
         (function (gensym "STEP"))
         (step (cond ((%accept "BY") (%take))
                     (t '(function cdr))))
         (next (gensym "LIST"))
         (value (gensym "ELEMENT"))
         (pairs (%pattern-pairs pattern type value))
         ;; The terminating atom is itself a tail. A simple ON variable
         ;; takes it with the rest of the parallel step, before the test.
         (simple-on-p (and on-p pattern (symbolp pattern)))
         (checks (when simple-on-p
                   (list `(when (atom ,cursor) (go ,*finish*))))))
    (flet ((bindings (tail)
             (cond (simple-on-p (list (list value tail)))
                   (on-p (list (%check `(atom ,tail)) (list value tail)))
                   (t (list (%check `(endp ,tail)) (list value `(car ,tail)))))))
      (values
       (list (list cursor source) (list function step))
       '() '()
       (list
        (%plan (bindings cursor) pairs checks)
        (%plan (cons (list next `(funcall ,function ,cursor)) (bindings next))
               (cons (list cursor next) pairs)
               checks))))))

(defun %across (pattern type)
  (let ((source (%take))
        (vector (gensym "VECTOR"))
        (limit (gensym "LENGTH"))
        (index (gensym "INDEX"))
        (next (gensym "INDEX"))
        (value (gensym "ELEMENT")))
    (values
     `((,vector ,source)
       (,limit (cond ((vectorp ,vector) (length ,vector))
                     (t (error 'type-error :datum ,vector :expected-type 'vector))))
       (,index 0))
     '() '()
     (list
      (%plan (list (%check `(>= ,index ,limit)) (list value `(aref ,vector ,index)))
             (%pattern-pairs pattern type value))
      (%plan (list (list next `(1+ ,index)) (%check `(>= ,next ,limit))
                   (list value `(aref ,vector ,next)))
             (cons (list index next) (%pattern-pairs pattern type value)))))))

(defun %equals (pattern type)
  (let* ((initial (%take))
         (next (cond ((%accept "THEN") (%take))
                     (t initial)))
         (value (gensym "VALUE")))
    (values '() '() '()
            (list (%plan (list (list value initial)) (%pattern-pairs pattern type value))
                  (%plan (list (list value next)) (%pattern-pairs pattern type value))))))

(defun %iterator-plan (iterator pattern type other key-p)
  (let ((tuple (gensym "ENTRY")))
    (%plan
     `((,tuple (multiple-value-list (,iterator)))
       ,(%check `(not (car ,tuple))))
     (append (%pattern-pairs pattern type `(,(if key-p 'second 'third) ,tuple))
             (%pattern-pairs other t `(,(if key-p 'third 'second) ,tuple))))))

(defun %being (pattern type)
  (unless (or (%accept "EACH") (%accept "THE"))
    (error "Expected EACH or THE after BEING in LOOP."))
  (let ((kind (%word (%take)))
        (source (gensym "SOURCE"))
        (iterator (gensym "ITERATOR")))
    (cond
      ((member kind '("HASH-KEY" "HASH-KEYS" "HASH-VALUE" "HASH-VALUES") :test 'equal)
       (unless (or (%accept "IN") (%accept "OF"))
         (error "Expected IN or OF before a LOOP hash table."))
       (let* ((table (%take))
              (key-p (member kind '("HASH-KEY" "HASH-KEYS") :test 'equal))
              (other nil))
         (when (%accept "USING")
           (let ((using (%take)))
             (unless (and (consp using) (consp (cdr using)) (null (cddr using))
                          (%word-p (car using) (if key-p "HASH-VALUE" "HASH-KEY")))
               (error "Malformed LOOP USING clause: ~S." using))
             (setq other (second using))))
         (values (list (list source table))
                 (cond (other (%variables other t)) (t '()))
                 (list (list 'with-hash-table-iterator (list iterator source) nil))
                 (let ((plan (%iterator-plan iterator pattern type other key-p)))
                   (list plan plan)))))
      ((member kind '("SYMBOL" "SYMBOLS" "PRESENT-SYMBOL" "PRESENT-SYMBOLS"
                     "EXTERNAL-SYMBOL" "EXTERNAL-SYMBOLS") :test 'equal)
       (let* ((package (cond ((or (%accept "IN") (%accept "OF")) (%take))
                             (t '*package*)))
              (statuses (cond ((member kind '("EXTERNAL-SYMBOL" "EXTERNAL-SYMBOLS") :test 'equal)
                                '(:external))
                               ((member kind '("PRESENT-SYMBOL" "PRESENT-SYMBOLS") :test 'equal)
                                '(:internal :external))
                               (t '(:internal :external :inherited))))
              (plan (%iterator-plan iterator pattern type nil t)))
         (values (list (list source `(list ,package))) '()
                 (list (list 'with-package-iterator (list* iterator source statuses) nil))
                 (list plan plan))))
      (t (error "Unknown LOOP BEING iteration: ~A." kind)))))

(defun %for ()
  (let ((setup '())
        (leaves '())
        (arithmetic-bindings '())
        (wrappers '())
        (drivers '()))
    (loop
      (let* ((pattern (%take))
             (type (%type))
             (variables (%variables pattern type))
             (word (%word (car *tokens*))))
        (multiple-value-bind (initial bindings extra driver)
            (cond ((%arithmetic-word-p word) (%arithmetic pattern type))
                  ((%accept "IN") (%list-driver pattern type nil))
                  ((%accept "ON") (%list-driver pattern type t))
                  ((%accept "ACROSS") (%across pattern type))
                  ((%accept "=") (%equals pattern type))
                  ((%accept "BEING") (%being pattern type))
                  (t (error "Unknown LOOP iteration before ~S." *tokens*)))
          (setq setup (append setup initial)
                leaves (append leaves variables)
                wrappers (append wrappers extra))
          (cond ((%arithmetic-word-p word)
                 (setq arithmetic-bindings (append arithmetic-bindings bindings)))
                (t (setq leaves (append leaves bindings))))
          (push driver drivers)))
      (unless (%accept "AND")
        (return)))
    (when setup
      (%wrapper 'let* setup))
    (dolist (wrapper wrappers)
      (push wrapper *wrappers*))
    (let ((bindings '())
          (defaults '()))
      (dolist (leaf leaves)
        (let ((binding (assoc (first leaf) arithmetic-bindings)))
          (unless binding
            (push (first leaf) defaults))
          (push (or binding (list (first leaf) (%zero (second leaf)))) bindings)))
      (dolist (binding arithmetic-bindings)
        (unless (assoc (first binding) bindings)
          (push binding bindings)))
      (when bindings
        (%wrapper 'let (nreverse bindings)
                  (cons `(ignorable ,@(mapcar 'first bindings))
                        (%declare-leaves leaves defaults)))))
    (push (nreverse drivers) *drivers*)))

(defun %with ()
  (let ((temps '())
        (bindings '())
        (leaves '())
        (defaults '()))
    (loop
      (let* ((pattern (%take))
             (type (%type))
             (variables (%variables pattern type)))
        (cond
          ((%accept "=")
           (let ((value (gensym "WITH")))
             (push (list value (%take)) temps)
             (setq bindings (append bindings (%pattern-pairs pattern type value)))))
          (t (dolist (variable variables)
               (push (first variable) defaults)
               (setq bindings (append bindings
                                      (list (list (first variable) (%zero (second variable)))))))))
        (setq leaves (append leaves variables)))
      (unless (%accept "AND")
        (return)))
    (when temps
      (%wrapper 'let (nreverse temps)))
    (when bindings
      (%wrapper 'let bindings
                (cons `(ignorable ,@(mapcar 'first bindings))
                      (%declare-leaves leaves defaults))))))

;; The host loads LOOP before the compiler defines SIMPLE-STYLE-WARNING.
#+miser-xc-host
(define-condition host-style-warning (style-warning simple-condition) ())

(defun %implicit-result (thereis always-or-never)
  "Return the form that supplies the value of the loop after FINALLY."
  (let ((accumulator (assoc nil *accumulators*))
        (test (or thereis always-or-never)))
    (when (and accumulator test)
      (error 'simple-program-error
             :format-control "In a LOOP with ~A, each accumulation clause must specify INTO."
             :format-arguments (list test)))
    (when (and thereis always-or-never)
      (warn '#+miser-xc-host host-style-warning
             #-miser-xc-host miser-internal/compiler/ir:simple-style-warning
            :format-control "THEREIS and ~A give LOOP different default results. Using T."
            :format-arguments (list always-or-never)))
    (cond (accumulator (third accumulator))
          (always-or-never t))))

(defun %accumulator (into kind type)
  (let ((entry (assoc into *accumulators*)))
    (cond
      (entry
       (unless (eq kind (second entry))
         (error "Incompatible accumulation clauses for ~S." into)))
      (t
       (when into (%register into))
       (setq entry (list into kind (or into (gensym "RESULT"))
                         (gensym "TAIL") (gensym "SEEN") type))
       (push entry *accumulators*)))
    entry))

(defun %accumulate (word)
  (let* ((form (%expression))
         (into (cond ((%accept "INTO") (%take)) (t nil)))
         (kind (cond ((member word '("COLLECT" "APPEND" "NCONC") :test 'equal) ':list)
                     ((member word '("SUM" "COUNT") :test 'equal) ':number)
                     (t ':extreme)))
         (type (cond ((eq kind ':list) t) (t (%type))))
         (entry (%accumulator into kind type))
         (variable (third entry))
         (tail (fourth entry))
         (seen (fifth entry))
         (value (gensym "VALUE")))
    (cond
      ((eq kind ':list)
       `(let ((,value ,(cond ((equal word "COLLECT") `(list ,form))
                             ((equal word "APPEND") `(copy-list ,form))
                             (t form))))
          (when ,value
            (cond (,tail (rplacd ,tail ,value))
                  (t (setq ,variable ,value)))
            (setq ,tail (last ,value)))))
      ((eq kind ':number)
       (cond ((equal word "COUNT") `(when ,form (setq ,variable (1+ ,variable))))
             (t `(setq ,variable (+ ,variable ,form)))))
      (t
       `(let ((,value ,form))
          (cond ((not ,seen) (setq ,variable ,value ,seen t))
                (t (setq ,variable (,(if (equal word "MAXIMIZE") 'max 'min)
                                    ,variable ,value)))))))))

(defun %accumulator-bindings ()
  (let ((bindings '())
        (declarations '()))
    (dolist (entry (reverse *accumulators*))
      (let ((variable (third entry))
            (kind (second entry))
            (type (sixth entry)))
        (push (list variable (if (eq kind ':list) nil (%numeric-zero type))) bindings)
        (case kind
          ((:list) (push (list (fourth entry) nil) bindings))
          ((:extreme) (push (list (fifth entry) nil) bindings)))
        (unless (or (eq type t) (null type) (not (%default-type-p type)))
          (push `(type ,type ,variable) declarations))))
    (values (nreverse bindings) (nreverse declarations))))

(defun %compound-forms ()
  (let ((forms '()))
    (loop
      (unless (and *tokens* (consp (car *tokens*)))
        (return))
      (push (%take) forms))
    (unless forms
      (error "Expected a compound form in LOOP before ~S." *tokens*))
    (nreverse forms)))

(defun %selectable-chain (it)
  "Parse clauses joined by AND. The word IT refers to the value of the test in
the first of them alone (CLHS 6.1.6)."
  (let ((forms (list (let ((*it* it)) (%selectable))))
        (*it* nil))
    (loop
      (unless (%accept "AND")
        (return))
      (push (%selectable) forms))
    (nreverse forms)))

(defun %conditional (unless-p)
  (let* ((test (%take))
         (it (gensym "IT"))
         (yes (%selectable-chain it))
         (no (cond ((%accept "ELSE") (%selectable-chain nil)) (t '()))))
    (%accept "END")
    `(let ((,it ,test))
       (cond (,(if unless-p `(not ,it) it) ,@yes)
             (t ,@no)))))

(defun %canonical (word)
  (cond ((member word '("DOING" "DO") :test 'equal) "DO")
        ((member word '("COLLECTING" "COLLECT") :test 'equal) "COLLECT")
        ((member word '("APPENDING" "APPEND") :test 'equal) "APPEND")
        ((member word '("NCONCING" "NCONC") :test 'equal) "NCONC")
        ((member word '("COUNTING" "COUNT") :test 'equal) "COUNT")
        ((member word '("SUMMING" "SUM") :test 'equal) "SUM")
        ((member word '("MAXIMIZING" "MAXIMIZE") :test 'equal) "MAXIMIZE")
        ((member word '("MINIMIZING" "MINIMIZE") :test 'equal) "MINIMIZE")
        (t word)))

(defun %selectable ()
  (let ((word (%canonical (%word (%take)))))
    (cond
      ((equal word "DO") `(progn ,@(%compound-forms)))
      ((equal word "RETURN") `(return-from ,*name* ,(%expression)))
      ((member word '("COLLECT" "APPEND" "NCONC" "COUNT" "SUM" "MAXIMIZE" "MINIMIZE")
               :test 'equal)
       (%accumulate word))
      ((member word '("IF" "WHEN" "UNLESS") :test 'equal)
       (%conditional (equal word "UNLESS")))
      (t (error "Not a selectable LOOP clause: ~S." word)))))

(defun %repeat ()
  (let ((counter (gensym "REPEAT"))
        (next (gensym "REPEAT")))
    (%wrapper 'let (list (list counter (%take))))
    (push (list (list (%plan (list (%check `(<= ,counter 0))) '())
                      (%plan (list (list next `(1- ,counter))
                                   (%check `(<= ,next 0)))
                             (list (list counter next)))))
          *drivers*)))

(defun %parse ()
  (let ((body '())
        (main-p nil)
        (thereis nil)
        (always-or-never nil))
    (when (%accept "NAMED")
      (setq *name* (%take))
      (unless (symbolp *name*)
        (error "Not a LOOP block name: ~S." *name*)))
    (loop
      (unless *tokens* (return))
      (let ((word (%word (car *tokens*))))
        (cond
          ((member word '("FOR" "AS" "WITH") :test 'equal)
           (when main-p
             (error "LOOP variable clauses must precede main clauses."))
           (%take)
           (cond ((equal word "WITH") (%with))
                 (t (%for))))
          ;; REPEAT is a termination test, which may follow main clauses. Its
          ;; count is still tested with the drivers, so the body runs N times.
          ((equal word "REPEAT")
           (%take)
           (%repeat))
          ((member word '("INITIALLY" "FINALLY") :test 'equal)
           (%take)
           (cond ((equal word "INITIALLY")
                  (setq *initially* (append *initially* (%compound-forms))))
                 (t (setq *finally* (append *finally* (%compound-forms))))))
          ((member word '("WHILE" "UNTIL") :test 'equal)
           (%take)
           (let* ((test (%take))
                  (form `(when ,(if (equal word "WHILE") `(not ,test) test)
                           (go ,*finish*))))
             (cond
               (main-p (push form body))
               (t (let ((plan (%plan '() '() (list form))))
                    (push (list (list plan plan)) *drivers*))))))
          (t
           (setq main-p t)
           (cond
             ((member word '("ALWAYS" "NEVER" "THEREIS") :test 'equal)
              (%take)
              (let ((test (%take))
                    (value (gensym "TEST")))
                (cond
                  ((equal word "THEREIS")
                   (setq thereis word)
                   (push `(let ((,value ,test))
                            (when ,value (return-from ,*name* ,value)))
                         body))
                  (t
                   (setq always-or-never word)
                   (push `(when ,(if (equal word "ALWAYS") `(not ,test) test)
                            (return-from ,*name* nil))
                         body)))))
             (t (push (%selectable) body)))))))
    (setq *result* (%implicit-result thereis always-or-never))
    (nreverse body)))

(defun expand-loop (clauses)
  "Expand the body CLAUSES of a simple or extended LOOP into portable Lisp.
Extended loops include a lexical LOOP-FINISH macro and use no recursion
or calls for their iteration control. Mixing THEREIS with ALWAYS or NEVER
signals a STYLE-WARNING and defaults to T. Using any of these tests with
an accumulation clause without INTO signals PROGRAM-ERROR."
  (cond
    ((every 'consp clauses)
     (let ((top (gensym "LOOP")))
       `(block nil (tagbody ,top ,@clauses (go ,top)))))
    (t
     (let* ((*tokens* clauses)
            (*variables* '())
            (*wrappers* '())
            (*drivers* '())
            (*accumulators* '())
            (*initially* '())
            (*finally* '())
            (*name* nil)
            (*finish* (gensym "FINISH"))
            (*result* nil)
            (*it* nil)
            (body (%parse))
            (first (gensym "FIRST"))
            (next (gensym "NEXT"))
            (run (gensym "BODY"))
            (drivers (reverse *drivers*)))
       (multiple-value-bind (bindings declarations) (%accumulator-bindings)
         `(block ,*name*
            ,(%wrap
              *wrappers*
              `(let ,bindings
                 ,@(if declarations `((declare ,@declarations)) '())
                 (macrolet ((loop-finish () '(go ,*finish*)))
                   (tagbody
                      ,@*initially*
                      (go ,first)
                      ,next
                      ,@(mapcar (lambda (group) (%iteration group nil)) drivers)
                      (go ,run)
                      ,first
                      ,@(mapcar (lambda (group) (%iteration group t)) drivers)
                      ,run
                      ,@body
                      (go ,next)
                      ,*finish*
                      ,@*finally*)
                   ,*result*)))))))))

(defmacro loop (&body clauses)
  "Iterate according to the simple or extended LOOP syntax of CLHS chapter 6."
  (expand-loop clauses))
