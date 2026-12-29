(defpackage #:miser-internal/kernel/hash-tables
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/kernel/widetags)
  (:import-from #:miser-internal/kernel/defstruct #:layout-of #:layout-name #:layout-length #:find-layout)
  (:import-from #:miser-internal/kernel/objects #:pathname-key-length)
  (:import-from #:miser-internal/conditions/types #:conditionp)
  (:import-from #:miser-internal/kernel/symbols #:name-hash)
  (:import-from #:miser-internal/kernel/environment
                #:*init-global-hook*
                #:*pending-definition-sources*
                #:*definition-source-recorder*
                #:*pending-source-file-handles*
                #:*source-file-interner*
                #:*pending-documented-symbols*
                #:*documented-symbol-recorder*)
  (:import-from #:miser-internal/kernel/lists #:list-remove-if)
  (:import-from #:miser-internal/kernel/locks
                #:make-lock #:lock-owner #:lock-payload #:grab-lock #:release-lock #:call-with-lock)
  (:import-from #:miser-internal/kernel/strings #:ensure-simple-string #:non-simple-string-p)
  (:import-from #:miser-ext
                #:defglobal
                #:define-hash-table-test #:hash-table-weakness #:hash-table-synchronized-p
                #:with-locked-hash-table #:weak-pointer #:make-weak-pointer #:weak-pointer-p
                #:weak-pointer-value #:weak-vector #:make-weak-vector #:weak-vector-p
                #:weak-vector-ref #:weak-vector-length
                #:finalize #:cancel-finalization #:gc #:get-bytes-consed)
  (:export
   #:*finalizers*
   #:refresh-relocation-epoch
   #:run-pending-finalizers
   #:call-saving
   #:call-deferring-finalizers
   #:raw-weak-vector-ref
   #:make-ephemeron
   #:published
   #:symbol-definition-source
   #:object-definition-source
   #:clear-definition-sources
   #:take-definition-sources
   #:restore-definition-sources
   #:call-with-materialized-source-files
   #:map-documented-symbols
   #:clear-documented-symbols)
  (:documentation
   "Hash tables (chapter 18 of the standard), with weakness and custom tests,
and weak pointers, weak vectors, ephemerons, and finalizers.

A table keeps its keys and values in pairs in a vector, in the order they were
added; removing an entry leaves a hole. Its index, a vector of 8-, 16-, or
32-bit numbers as the table's size needs, maps the hash of a key, open-addressed
with linear probing, to the number of its pair plus one, or 0. When the pairs
fill the vector, the table rebuilds both vectors with its entries in order, at
twice the size unless half the pairs are holes. They are made when the table
gets its first entry. GETHASH and its setf find the keys of EQ tables, and of
EQL tables other than numbers, with an inline probe. A weak table keeps its
pairs in a weak vector, in which the collector replaces dead pairs with
tombstones and counts them; the next operation on the table rebuilds it if it
has any.

EQ and EQL tables hash most objects by address, which does not change while
the program runs. A table that has hashed a key by address records the
relocation epoch of its index, so that it rebuilds the index after an image is
loaded at another address, and is kept in *ADDRESS-TABLES*, through which
CALL-SAVING drops such indexes before a world is saved. The saved world then
depends only on the order of the entries, not on addresses.

A synchronized table has a lock that each operation on it holds; another table
gets one when WITH-LOCKED-HASH-TABLE is first used on it. The lock is
recursive, so the body of WITH-LOCKED-HASH-TABLE, and the function of MAPHASH,
can use the table.

After a collection in which a weak pointer died, the collector requests the
FINALIZERS-PENDING trap, whose handler, like GC and the REPL, runs the
finalizers of dead objects, which are found through weak pointers."))

(in-package #:miser-internal/kernel/hash-tables)

;;;; Weak objects

(defconstant +weakness-element+ 1)
(defconstant +weakness-key+ 2)
(defconstant +weakness-value+ 3)
(defconstant +weakness-key-and-value+ 4)
(defconstant +weakness-key-or-value+ 5)

(defun make-weak-pointer (object)
  "Return a weak pointer to OBJECT."
  (let ((pointer (%allocate ':weak-pointer 0)))
    (%object-set pointer ':weak-pointer ':value object)
    pointer))

(defun weak-pointer-p (object)
  "True if OBJECT is a weak pointer, an object of the type WEAK-POINTER."
  (= (%type-code object) +widetag-weak-pointer+))

(defun weak-pointer-value (pointer)
  "Return the object POINTER refers to and true, or NIL and NIL if it is dead."
  (unless (weak-pointer-p pointer)
    (error 'type-error :datum pointer :expected-type 'weak-pointer))
  (let ((value (%object-ref pointer ':weak-pointer ':value)))
    (cond ((%unboundp value) (values nil nil))
          (t (values value t)))))

(defun make-weak-vector (length &key (initial-element nil))
  "Return a weak vector of LENGTH elements, each initially INITIAL-ELEMENT, that
do not keep their objects alive; a dead element reads as NIL. A weak vector
is of the type WEAK-VECTOR, not a vector: WEAK-VECTOR-REF and
WEAK-VECTOR-LENGTH access it."
  (let ((vector (%primitive 'make-weak-vector length +weakness-element+)))
    (when initial-element
      (dotimes (i length)
        (%object-set-x vector (+ i 3) initial-element)))
    vector))

(defun weak-vector-p (object)
  "True if OBJECT is a weak vector, an object of the type WEAK-VECTOR."
  (= (%type-code object) +widetag-weak-vector+))

(defun weak-vector-length (vector)
  "Return the number of elements of the weak VECTOR."
  (unless (weak-vector-p vector)
    (error 'type-error :datum vector :expected-type 'weak-vector))
  (%header-info vector))

(defun %check-weak-vector-index (vector index)
  "Signal a TYPE-ERROR unless VECTOR is a weak vector and INDEX one of its
indices."
  (unless (weak-vector-p vector)
    (error 'type-error :datum vector :expected-type 'weak-vector))
  (unless (and (integerp index) (< -1 index (%header-info vector)))
    (error 'type-error :datum index :expected-type `(integer 0 (,(%header-info vector))))))

(declaim (inline raw-weak-vector-ref))
(defun raw-weak-vector-ref (vector index)
  "Read element INDEX of VECTOR, known to be a weak vector with that element."
  (%object-ref-x vector (+ index 3)))

(defun weak-vector-ref (vector index)
  "Return element INDEX of the weak VECTOR."
  (%check-weak-vector-index vector index)
  (raw-weak-vector-ref vector index))

(defun %set-weak-vector-ref (vector index value)
  (%check-weak-vector-index vector index)
  (%object-set-x vector (+ index 3) value)
  value)

(defsetf weak-vector-ref %set-weak-vector-ref)

(%set-documentation 'weak-pointer 'type
                    (%cold-string "The type and built-in class of weak pointers, which MAKE-WEAK-POINTER
makes."))
(%set-documentation 'weak-vector 'type
                    (%cold-string "The type and built-in class of weak vectors, which MAKE-WEAK-VECTOR makes.
A weak vector is not a vector."))

(defun make-ephemeron (key value)
  "Return a weak vector of one pair, KEY and VALUE, that holds VALUE only while
something else keeps KEY alive."
  (let ((vector (%primitive 'make-weak-vector 2 +weakness-key+)))
    (%object-set-x vector 3 key)
    (%object-set-x vector 4 value)
    vector))

;;;; Finalizers

(defmacro published (form)
  "Return the value of FORM, which reads a place that other threads set, with
compare-and-swap, to objects they made, such as the lists of a registry, so
that what they stored in those objects before is seen too. The relaxed read is
followed by a fence, which acquires what the compare-and-swap released."
  `(multiple-value-prog1 ,form (%primitive 'memory-barrier)))

;;; The collector requests the FINALIZERS-PENDING trap when a weak pointer dies,
;;; so finalizers run at a safepoint of whatever the program is doing. The
;;; registry is therefore changed only with compare-and-swap.

(defvar *finalizers* '()
  "The registered finalizers, as (weak-pointer function . dont-save).")

(defvar *due-finalizers* '()
  "Detached dead finalizer entries waiting to run, in registration order.")

(defvar *running-finalizers* nil
  "True while the current thread runs finalizers, defers them, or saves a world:
T inside RUN-PENDING-FINALIZERS or CALL-DEFERRING-FINALIZERS, :DEFERRED while a
hash table operation defers them, or :PENDING if finalizers became due then.")

(defun %flush-pending-at-cleanup ()
  (when (eql (%primitive 'cleanup-depth) 1)
    (let ((pending (eq *running-finalizers* ':pending)))
      ;; Clear :DEFERRED before CLEANUP-END and re-arm PENDING_FINALIZERS so the
      ;; VM's cleanup_depth and fiber interrupt_hold checks govern delivery.
      (setq *running-finalizers* nil)
      (when pending
        (%primitive 'interrupt-thread nil)))))

(defun finalize (object function &key dont-save)
  "Arrange for FUNCTION, of no arguments, to be called after OBJECT dies, and
return OBJECT. FUNCTION must not refer to OBJECT, or OBJECT never dies. If
DONT-SAVE, the finalizer is dropped when a world is saved."
  (let ((entry (list* (make-weak-pointer object) function dont-save)))
    (loop
      (let ((old *finalizers*))
        (when (eq (%primitive 'cas-symbol-value '*finalizers* old (cons entry old)) old)
          (return object))))))

(defun cancel-finalization (object)
  "Remove the finalizers of OBJECT, and return OBJECT."
  (loop
    (let* ((old (published *finalizers*))
           (new (list-remove-if (lambda (entry) (eq (weak-pointer-value (car entry)) object))
                                old)))
      (when (eq (%primitive 'cas-symbol-value '*finalizers* old new) old)
        (return object)))))

(defun run-pending-finalizers ()
  "Call the finalizers of the objects that have died, each once, warning of the
errors they signal, and return NIL. Within a finalizer, return at once; the
finalizers of the objects that die meanwhile are called after it."
  (cond (*running-finalizers*
         (when (eq *running-finalizers* ':deferred)
           (setq *running-finalizers* ':pending))
         nil)
        (t (let ((*running-finalizers* t)
                 (due '())
                 (fresh '()))
             (unwind-protect
                  (loop
                    (loop
                      (let ((old (published *due-finalizers*)))
                        (unless old
                          (return))
                        (when (eq (%primitive 'cas-symbol-value '*due-finalizers* old '()) old)
                          (setq due old)
                          (return))))
                    (loop
                      (let* ((old (published *finalizers*))
                             (batch '())
                             (new (list-remove-if
                                   (lambda (entry)
                                     (unless (nth-value 1 (weak-pointer-value (car entry)))
                                       (push entry batch)
                                       t))
                                   old)))
                        (when (null batch)
                          (return))
                        (when (eq (%primitive 'cas-symbol-value '*finalizers* old new) old)
                          (setq fresh batch)
                          (return))))
                    (when fresh
                      (setq due (cond ((null due) fresh)
                                      (t (append due fresh)))
                            fresh '()))
                    (unless due
                      (return nil))
                    (loop
                      (unless due
                        (return))
                      (let ((function (car (cdr (pop due)))))
                        (handler-case (funcall function)
                          (error (condition)
                            (warn "The finalizer ~S signaled an error: ~A"
                                  function condition))))))
               (when (or due fresh)
                 (let ((rest (cond ((null fresh) due)
                                   ((null due) fresh)
                                   (t (append due fresh)))))
                   (loop
                     (let ((old *due-finalizers*))
                       (when (eq (%primitive 'cas-symbol-value '*due-finalizers* old
                                             (append rest old))
                                 old)
                         (return)))))))))))

(defun gc (&key full)
  "Collect garbage, including the image if FULL, then run the finalizers of the
objects that died. Return NIL."
  (%primitive 'gc full)
  (run-pending-finalizers)
  nil)

(defun get-bytes-consed ()
  "Return the number of bytes that the program has allocated since it started,
counting the space that each thread has taken for its allocations, which
grows and never falls."
  (svref (%primitive 'heap-statistics) 1))

(defun call-deferring-finalizers (function)
  "Call FUNCTION and return its values, leaving the finalizers of the objects
that die meanwhile to the next time finalizers run, such as the next GC."
  (let ((*running-finalizers* t))
    (funcall function)))

(miser-internal/kernel/traps:set-trap-handler 'finalizers-pending 'run-pending-finalizers)

;;;; Hashing

(declaim (inline %mix))
(defun %mix (hash value)
  (logand (+ (* hash 31) value) #xFFFFFFF))

(declaim (inline %address-hash))
(defun %address-hash (object)
  "Return a hash of OBJECT by its address: the low 28 bits of the address word,
times an odd constant, shifted right 28 bits, so that each bit of the hash
depends on all of them. Objects made one after another lie a few words apart,
and their addresses themselves would fill runs of entries of an index, which
linear probing then walks."
  (logand (ash (* (logand (%primitive 'address object) #xFFFFFFF) #x9E3779B1) -28) #xFFFFFFF))

(declaim (inline %eq-hash))
(defun %eq-hash (object)
  "Return the hash of OBJECT for EQ, and true if it depends on its address."
  (cond ((symbolp object) (values (logand (%header-info object) #xFFFFFFF) nil))
        ((%typep object ':fixnum) (values (logand object #xFFFFFFF) nil))
        ((characterp object) (values (char-code object) nil))
        (t (values (%address-hash object) t))))

(defun %eql-hash (object)
  (cond ((%typep object ':fixnum) (%eq-hash object))
        ((numberp object) (values (%number-hash object) nil))
        (t (%eq-hash object))))

(defun %integer-hash (integer)
  "Fold the bits of INTEGER into a hash, which for a fixnum is its EQ hash."
  (let ((hash 0))
    (loop
      (when (%typep integer ':fixnum)
        (return (%mix hash (logand integer #xFFFFFFF))))
      (setq hash (%mix hash (logand integer #xFFFFFFF))
            integer (ash integer -28)))))

(defun %number-hash (number)
  "Return a hash of NUMBER that is the same for EQL numbers."
  (cond ((integerp number) (%integer-hash number))
        ((%typep number ':single-float) (%integer-hash (%primitive 'single-bits number)))
        ((floatp number) (%integer-hash (%primitive 'double-bits number)))
        ((rationalp number) (%mix (%integer-hash (numerator number))
                                  (%integer-hash (denominator number))))
        (t (%mix (%number-hash (realpart number)) (%number-hash (imagpart number))))))

(defun %equalp-number-hash (number)
  "Return a hash of NUMBER that is the same for = numbers. A real that is an
integer hashes as that integer; one whose denominator is a power of two, as
all floats are, by its odd numerator and that power; any other, by its
numerator and denominator."
  (cond ((complexp number)
         (let ((real-hash (%equalp-number-hash (realpart number))))
           (cond ((zerop (imagpart number)) real-hash)
                 (t (%mix real-hash (%equalp-number-hash (imagpart number)))))))
        ((integerp number) (%integer-hash number))
        ((floatp number)
         (cond ((>= (logand (%primitive 'float-classify number) 7) 3)
                ;; Infinities and NaNs are not rationals.
                31)
               (t (let* ((parts (%primitive 'float-decode number))
                         (significand (svref parts 0)))
                    (cond ((eql significand 0) (%integer-hash 0))
                          (t (let* ((zeros (- (integer-length (logand significand
                                                                       (- significand)))
                                              1))
                                    (odd (* (svref parts 2) (ash significand (- zeros))))
                                    (exponent (+ (svref parts 1) zeros)))
                               (cond ((>= exponent 0) (%integer-hash (ash odd exponent)))
                                     (t (%mix (%integer-hash odd) (- exponent)))))))))))
        (t (let ((denominator (denominator number)))
             (%mix (%integer-hash (numerator number))
                   (cond ((eql (logand denominator (- denominator 1)) 0)
                          (- (integer-length denominator) 1))
                         (t (%integer-hash denominator))))))))

(defun %array-hash (array depth function)
  "Mix the hashes that FUNCTION, of an element and DEPTH, returns for the active
elements of ARRAY, and return the hash and true if one depends on an address."
  (let ((hash 0)
        (address nil))
    (dotimes (i (cond ((vectorp array) (length array)) (t (array-total-size array)))
                (values hash address))
      (multiple-value-bind (element-hash element-address)
          (funcall function (row-major-aref array i) depth)
        (setq hash (%mix hash element-hash)
              address (or address element-address))))))

(defun %string-hash (string fold)
  (let ((hash 0)
        (offset 0)
        (end (%byte-length string)))
    (cond (fold
           (loop
             (when (>= offset end)
               (return hash))
             (multiple-value-bind (character next) (miser-internal/kernel/strings:decode-char string offset)
               (setq hash (%mix hash (char-code (char-upcase character)))
                     offset next))))
          (t (logand (name-hash string) #xFFFFFFF)))))

(defun %equal-hash (object depth)
  "Return the hash of OBJECT for EQUAL, and true if it depends on an address."
  (cond ((consp object)
         (cond ((<= depth 0) (values 17 nil))
               (t (multiple-value-bind (car-hash car-address)
                      (%equal-hash (car object) (- depth 1))
                    (multiple-value-bind (cdr-hash cdr-address)
                        (%equal-hash (cdr object) (- depth 1))
                      (values (%mix car-hash cdr-hash) (or car-address cdr-address)))))))
        ;; The last clause would hash these too, but most elements of keys that
        ;; are lists are symbols or fixnums, so test for them first.
        ((or (symbolp object) (%typep object ':fixnum)) (%eq-hash object))
        ((simple-string-p object) (values (%string-hash object nil) nil))
        ((non-simple-string-p object) (values (%string-hash (ensure-simple-string object) nil) nil))
        ((bit-vector-p object) (%array-hash object depth '%equal-hash))
        ((and (%typep object ':structure) (pathnamep object))
         (let ((hash 37)
               (address nil))
           (dotimes (i (pathname-key-length (layout-of object)) (values hash address))
             (multiple-value-bind (slot-hash slot-address)
                 (%equal-hash (%object-ref-x object (+ i 2)) (- depth 1))
               (setq hash (%mix hash slot-hash)
                     address (or address slot-address))))))
        (t (%eql-hash object))))

(defun %equalp-hash (object depth)
  "Return the hash of OBJECT for EQUALP, and true if it depends on an address."
  (cond ((numberp object) (values (%equalp-number-hash object) nil))
        ((characterp object) (values (char-code (char-upcase object)) nil))
        ((<= depth 0) (values 29 nil))
        ((simple-string-p object) (values (%string-hash object t) nil))
        ((non-simple-string-p object) (values (%string-hash (ensure-simple-string object) t) nil))
        ((consp object)
         (multiple-value-bind (car-hash car-address) (%equalp-hash (car object) (- depth 1))
           (multiple-value-bind (cdr-hash cdr-address) (%equalp-hash (cdr object) (- depth 1))
             (values (%mix car-hash cdr-hash) (or car-address cdr-address)))))
        ((arrayp object) (%array-hash object (- depth 1) '%equalp-hash))
        ((%typep object ':structure)
         (let ((layout (layout-of object)))
           (cond ((hash-table-p object) (values (hash-table-count object) nil))
                 (t (let ((hash (logand (%header-info (layout-name layout)) #xFFFFFFF))
                          (address nil))
                      (dotimes (i (min (layout-length layout) 4) (values hash address))
                        (multiple-value-bind (slot-hash slot-address)
                            (%equalp-hash (%object-ref-x object (+ i 2)) (- depth 1))
                          (setq hash (%mix hash slot-hash)
                                address (or address slot-address)))))))))
        (t (%eql-hash object))))

;;;; Tables

(defstruct (hash-table (:constructor %make-hash-table
                           (test test-function hash-function kind weakness size
                            rehash-size rehash-threshold offset lock))
                       (:predicate hash-table-p) (:copier nil) (:conc-name %table-)
                       (:print-object %print-hash-table))
  (test nil :read-only t)
  (test-function nil :read-only t)
  (hash-function nil :read-only t)
  (kind nil :read-only t)
  (weakness nil :read-only t)
  (size nil :read-only t)
  (rehash-size nil :read-only t)
  (rehash-threshold nil :read-only t)
  (count 0 :read-only t)
  (fill 0 :read-only t)
  (vector nil :read-only t)
  (index nil :read-only t)
  (offset 1 :read-only t)
  (epoch 0 :read-only t)
  (address-p nil :read-only t)
  (lock nil :read-only t)
  (generation 0 :read-only t))

;;; SIZE is the number of entries of the index, and FILL the number of pairs in
;;; use, holes included. A table's offset is the word of its vector that holds
;;; the key of its first pair: 1 in a simple vector, 3 in a weak vector.
;;;
;;; The operations on tables read and write the slots directly, after checking
;;; once that the table is one, since each accessor call checks it again.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun %slot-word (slot)
    "Return the word of a hash table that holds SLOT, in the order of the
DEFSTRUCT above."
    (+ 2 (position slot '(test test-function hash-function kind weakness size rehash-size
                          rehash-threshold count fill vector index offset epoch address-p
                          lock generation)))))

(defmacro %slot (table slot)
  "Read SLOT of TABLE, a hash table."
  `(%object-ref-x ,table ,(%slot-word slot)))

(defmacro %set-slot (table slot value)
  "Set SLOT of TABLE, a hash table, to VALUE."
  `(%object-set-x ,table ,(%slot-word slot) ,value))

(eval-when (:compile-toplevel :execute)
  (defmacro %bump-generation (table)
    `(%set-slot ,table generation
                (logand (+ (%slot ,table generation) 1) most-positive-fixnum))))

(defmacro %cas-slot (table slot old new)
  "Set SLOT of TABLE, a hash table, to NEW if it is OLD, atomically, and return
its previous value."
  `(%primitive 'compare-and-swap ,table ,(%slot-word slot) ,old ,new))

(defmacro %check-table (table)
  "Signal a TYPE-ERROR unless the variable TABLE holds a hash table."
  `(unless (and (%typep ,table ':structure)
                (eq (%object-ref ,table ':structure-instance ':layout)
                    (load-time-value (find-layout 'hash-table t) t)))
     (error 'type-error :datum ,table :expected-type 'hash-table)))

;;; A table's lock is NIL, or an internal lock (src/kernel/locks.lisp) whose
;;; payload says whether the table is synchronized, so that every operation on
;;; it holds the lock, rather than only WITH-LOCKED-HASH-TABLE. An operation
;;; that must hold the lock calls itself again holding it.

(declaim (inline %must-lock-p))
(defun %must-lock-p (table)
  "True if TABLE, a hash table, is synchronized and the current thread does not
hold its lock."
  (let ((lock (%slot table lock)))
    (and lock
         (lock-payload lock)
         (not (eql (lock-owner lock) (%primitive 'current-thread))))))

(defun %call-locked (table function)
  "Call FUNCTION holding the lock of TABLE, which gets one if it has none, and
return its values, deferring finalizers until the lock is released."
  (%check-table table)
  (let ((lock (or (%slot table lock)
                  (let ((new (make-lock nil)))
                    (or (%cas-slot table lock nil new) new))))
        (self (%primitive 'current-thread)))
    (cond ((eql (lock-owner lock) self)
           (funcall function))
          (*running-finalizers*
           (unwind-protect
                (progn
                  (grab-lock lock self)
                  (funcall function))
             (release-lock lock self)))
          (t (let ((*running-finalizers* ':deferred))
               (unwind-protect
                    (progn
                      (grab-lock lock self)
                      (funcall function))
                 (release-lock lock self)
                 (%flush-pending-at-cleanup)))))))

(defmacro with-locked-hash-table ((table) &body body)
  "Evaluate BODY holding the lock of TABLE, and return its values. Meanwhile,
no other thread uses TABLE in WITH-LOCKED-HASH-TABLE, or at all if TABLE is
synchronized."
  (let ((fn (gensym "HT-LOCK")))
    `(flet ((,fn () ,@body))
       (declare (%trusted-dynamic-extent #',fn))
       (%call-locked ,table #',fn))))

(defun hash-table-synchronized-p (table)
  "True if every operation on TABLE holds its lock, as for a table made with
:SYNCHRONIZED true."
  (%check-table table)
  (let ((lock (%slot table lock)))
    (and lock (lock-payload lock) t)))

(defun %print-hash-table (table stream)
  (when *print-readably*
    (error 'print-not-readable :object table))
  (format stream "#<HASH-TABLE :TEST ~S :COUNT ~D ~X>" (%table-test table) (%table-count table)
          (%primitive 'address table)))

(defvar *hash-table-tests* '()
  "Tests defined with DEFINE-HASH-TABLE-TEST, as (name test-function . hash-function).")

(defmacro define-hash-table-test (name hash-function)
  "Make NAME, a symbol naming a function of two arguments, a hash table test
whose hash function is the value of HASH-FUNCTION, and return NAME."
  `(%define-hash-table-test ',name ,hash-function))

(defun %define-hash-table-test (name hash-function)
  (let ((entry (assoc name *hash-table-tests*)))
    (cond (entry (setf (cdr entry) (cons (fdefinition name) hash-function)))
          (t (push (cons name (cons (fdefinition name) hash-function)) *hash-table-tests*))))
  name)

(defglobal *relocation-epoch* (%primitive 'relocation-counter)
  "The VM's relocation counter, cached for hash table checks and refreshed when
a world starts.")

(defun refresh-relocation-epoch ()
  "Update *RELOCATION-EPOCH* from the VM's relocation counter."
  ;; Give *RUNNING-FINALIZERS* a thread-local slot before callers compile.
  (let ((*running-finalizers* *running-finalizers*))
    (setq *relocation-epoch* (%primitive 'relocation-counter))))

(declaim (inline %epoch))
(defun %epoch ()
  "Return the VM's relocation counter, which changes when an image is loaded at
an address other than the one it was saved for."
  *relocation-epoch*)

(defun %weakness-kind (weakness)
  (case weakness
    ((nil) nil)
    ((:key) +weakness-key+)
    ((:value) +weakness-value+)
    ((:key-and-value) +weakness-key-and-value+)
    ((:key-or-value) +weakness-key-or-value+)
    (otherwise (error 'type-error :datum weakness
                                  :expected-type '(member nil :key :value :key-and-value
                                                   :key-or-value)))))

(defun %capacity (size)
  "Return the size of the index of a table for SIZE entries: a power of two, at
least 8, of which SIZE is at most three quarters."
  (let ((capacity 8))
    (loop
      (when (>= (* capacity 3) (* size 4))
        (return capacity))
      (setq capacity (* capacity 2)))))

(declaim (inline %limit))
(defun %limit (size)
  "Return the number of pairs of a table whose index has SIZE entries."
  (- size (ash size -2)))

(declaim (inline %home))
(defun %home (hash mask)
  "Return the entry of an index of MASK + 1 entries where probing for HASH
starts. HASH is scrambled first: the EQ hash of a fixnum or character is its
value, and runs of consecutive keys, taken modulo the index's size, would
overlap in long clusters that linear probing walks entry by entry."
  (logand (ash (* hash #x9E3779B1) -28) mask))

;;; The slots of a table are read one by one, so an operation on an ordinary
;;; table that another thread changes meanwhile can pair a vector with an index
;;; or fill of another age. It may then miss an entry or signal an error, but
;;; must not read or write past the end of the vector it holds.

(defun %signal-changed-table ()
  (error "A hash table was changed by another thread during an operation on it. ~
          Share it with :SYNCHRONIZED or WITH-LOCKED-HASH-TABLE."))

(declaim (inline %checked-word))
(defun %checked-word (vector offset word)
  "Return WORD, the word of a key, after checking that VECTOR, a vector of pairs
whose first key is at word OFFSET, has that pair."
  (unless (< word (+ offset (%header-info vector)))
    (%signal-changed-table))
  word)

(declaim (inline %pairs-held))
(defun %pairs-held (vector fill)
  "Return FILL, or the number of pairs that VECTOR has room for if it is less."
  (min fill (ash (%header-info vector) -1)))

(declaim (inline %empty-slot))
(defun %empty-slot (index mask hash)
  "Return the first empty entry of INDEX, which has MASK + 1 entries, from HASH."
  (let ((slot (%home hash mask)))
    (loop
      (when (eql (%aref1 index slot) 0)
        (return slot))
      (setq slot (logand (+ slot 1) mask)))))

(declaim (inline %tombstone-p))
(defun %tombstone-p (object)
  (= (%type-code object) +type-code-tombstone-marker+))

(defun %rebuild (table grow-p)
  "Give TABLE new vectors, doubling its index when GROW-P and more than half its
limit is live, with its entries in order, and return its vector of pairs. TABLE
keeps its old vectors until the new ones are complete, and retries if a
finalizer or hash function mutates TABLE meanwhile."
  (loop
    (let* ((gen (%slot table generation))
           (old (%slot table vector))
           (old-size (%slot table size))
           (size (cond ((and grow-p (> (* 2 (%slot table count)) (%limit old-size)))
                        (* 2 old-size))
                       (t old-size)))
           (offset (%slot table offset))
           (kind (%weakness-kind (%slot table weakness)))
           (vector (cond (kind (%primitive 'make-weak-vector (* 2 (%limit size)) kind))
                         (t (%allocate-vector ':simple-vector (* 2 (%limit size))))))
           (index (cond ((<= size 256) (%allocate-vector ':u8-vector size))
                        ((<= size 65536) (%allocate-vector ':u16-vector size))
                        (t (%allocate-vector ':u32-vector size))))
           (aborted nil)
           (fill 0))
      (when old
        (dotimes (i (%pairs-held old (%slot table fill)))
          (unless (eql (%slot table generation) gen)
            (setq aborted t)
            (return))
          (let ((key (%object-ref-x old (+ offset (* 2 i))))
                (value (%object-ref-x old (+ offset (* 2 i) 1))))
            (unless (or (%unboundp key) (%tombstone-p key) (%tombstone-p value))
              (let ((hash (%hash table key)))
                (unless (eql (%slot table generation) gen)
                  (setq aborted t)
                  (return))
                (%object-set-x vector (%checked-word vector offset (+ offset (* 2 fill))) key)
                (%object-set-x vector (+ offset (* 2 fill) 1) value)
                (setq fill (+ fill 1))
                (%set-aref1 index (%empty-slot index (- size 1) hash) fill))))))
      (when (and (not aborted) (eql (%slot table generation) gen))
        (let ((dropped (eql (%slot table epoch) -1)))
          (%set-slot table vector vector)
          (%set-slot table index index)
          (%set-slot table size size)
          (%set-slot table fill fill)
          (%set-slot table count fill)
          (%set-slot table epoch (%epoch))
          (%bump-generation table)
          (when dropped
            (%register-address-table table))
          (return (%slot table vector)))))))

(defun make-hash-table (&key (test 'eql) (size 16) (rehash-size 2.0 rehash-size-p)
                             (rehash-threshold 0.75 rehash-threshold-p)
                             weakness hash-function synchronized)
  "Return a new hash table whose keys are compared with TEST: EQ, EQL, EQUAL,
EQUALP, a test defined by DEFINE-HASH-TABLE-TEST, or the function of one of
them; or any function of two arguments with HASH-FUNCTION. WEAKNESS is NIL,
:KEY, :VALUE, :KEY-AND-VALUE, or :KEY-OR-VALUE. If SYNCHRONIZED, each operation
on the table holds its lock, so that threads can share it. The table's vector
of pairs is made when it gets its first entry."
  (unless (and (integerp size) (>= size 0))
    (error 'type-error :datum size :expected-type '(integer 0)))
  ;; The defaults go unchecked, since the kernel makes tables before the
  ;; numeric functions are defined.
  (unless (or (not rehash-size-p)
              (and (integerp rehash-size) (>= rehash-size 1))
              (and (floatp rehash-size) (> rehash-size 1)))
    (error 'type-error :datum rehash-size :expected-type '(or (integer 1) (float (1.0)))))
  (unless (or (not rehash-threshold-p)
              (and (realp rehash-threshold) (<= 0 rehash-threshold 1)))
    (error 'type-error :datum rehash-threshold :expected-type '(real 0 1)))
  (let* ((name (cond ((symbolp test) test)
                     ((eq test #'eq) 'eq)
                     ((eq test #'eql) 'eql)
                     ((eq test #'equal) 'equal)
                     ((eq test #'equalp) 'equalp)
                     ((not hash-function)
                      (dolist (entry *hash-table-tests* test)
                        (when (eq (car (cdr entry)) test)
                          (return (car entry)))))
                     (t test)))
         (kind (cond (hash-function ':custom)
                     (t (case name
                          ((eq) ':eq)
                          ((eql) ':eql)
                          ((equal) ':equal)
                          ((equalp) ':equalp)
                          (otherwise ':custom)))))
         (custom (and (eq kind ':custom) (not hash-function) (assoc name *hash-table-tests*))))
    (when (and (eq kind ':custom) (not hash-function) (not custom))
      (error "~S is not a hash table test." test))
    (%make-hash-table name
                      (cond ((not (eq kind ':custom)) nil)
                            (custom (car (cdr custom)))
                            ((symbolp name) (fdefinition name))
                            (t name))
                      (cond (hash-function hash-function)
                            (custom (cdr (cdr custom))))
                      kind weakness (%capacity size) rehash-size rehash-threshold
                      (cond ((%weakness-kind weakness) 3) (t 1))
                      (and synchronized (make-lock t)))))

(defun hash-table-size (table)
  "Return the number of entries TABLE can hold before it grows."
  (%limit (%table-size table)))
(defun hash-table-rehash-size (table) "Return the rehash size of TABLE." (%table-rehash-size table))
(defun hash-table-rehash-threshold (table) "Return the rehash threshold of TABLE." (%table-rehash-threshold table))
(defun hash-table-test (table) "Return the test of TABLE." (%table-test table))
(defun hash-table-weakness (table) "Return the weakness of TABLE." (%table-weakness table))

(defun %hash (table key)
  "Return the hash of KEY in TABLE, and true if it depends on KEY's address."
  (case (%slot table kind)
    ((:eq) (%eq-hash key))
    ((:eql) (%eql-hash key))
    ((:equal) (%equal-hash key 4))
    ((:equalp) (%equalp-hash key 4))
    (otherwise (values (logand (funcall (%slot table hash-function) key) #xFFFFFFF) nil))))

(defun %same-key-p (table key other)
  "True if KEY and OTHER, a key of TABLE, are the same key in TABLE."
  (case (%slot table kind)
    ((:eq) (eq key other))
    ((:eql) (eql key other))
    ((:equal) (equal key other))
    ((:equalp) (equalp key other))
    (otherwise (funcall (%slot table test-function) key other))))

(declaim (inline %prepare))
(defun %prepare (table)
  "Return the vector of pairs of TABLE, or NIL if it has none yet, after
rebuilding TABLE if the collector removed pairs from it, or if its index
depends on addresses and is out of date."
  (let ((vector (%slot table vector)))
    (cond ((and vector
                (or (and (%slot table weakness)
                         (not (eq (%object-ref vector ':weak-vector ':dead-count) 0)))
                    (and (%slot table address-p) (not (eq (%slot table epoch) (%epoch))))))
           (%rebuild table nil))
          (t vector))))

(defun hash-table-count (table)
  "Return the number of entries of TABLE."
  (%check-table table)
  (when (%must-lock-p table)
    (return-from hash-table-count (%call-locked table (lambda () (hash-table-count table)))))
  (%prepare table)
  (%slot table count))

(declaim (inline %eq-key-p))
(defun %eq-key-p (table key)
  "True if KEY is found in TABLE by %EQ-PROBE: TABLE is not weak and compares
with EQ, or with EQL and KEY is not a number other than a fixnum."
  (and (null (%slot table weakness))
       (let ((kind (%slot table kind)))
         (or (eq kind ':eq)
             (and (eq kind ':eql)
                  (or (symbolp key) (consp key) (%typep key ':fixnum)
                      (%typep key ':structure) (not (numberp key))))))))

(declaim (inline %eq-probe))
(defun %eq-probe (vector index mask key hash)
  "Return the word of VECTOR, the simple vector of pairs of a table for which
%EQ-KEY-P is true of KEY, that holds KEY, or NIL, and the index slot. INDEX is
the table's index, of MASK + 1 entries, and HASH is KEY's."
  (let ((slot (%home hash mask)))
    (loop
      (let ((entry (%aref1 index slot)))
        (when (eql entry 0)
          (return (values nil slot)))
        (let ((word (%checked-word vector 1 (- (* 2 entry) 1))))
          (when (eq (%object-ref-x vector word) key)
            (return (values word slot)))))
      (setq slot (logand (+ slot 1) mask)))))

(defun %find (table gen vector key hash)
  "Return the word of VECTOR, TABLE's vector of pairs at generation GEN, that
holds KEY, whose hash is HASH, or NIL; and the entry of TABLE's index for KEY's
pair, or else the empty entry that ends the run of entries from HASH."
  (unless (eql (%slot table generation) gen)
    (return-from %find (values nil nil)))
  (let* ((index (%slot table index))
         (mask (- (%slot table size) 1))
         (offset (%slot table offset))
         (slot (%home hash mask)))
    (loop
      (let ((entry (%aref1 index slot)))
        (when (eql entry 0)
          (return (values nil slot)))
        (let* ((word (%checked-word vector offset (+ offset (* 2 (- entry 1)))))
               (other (%object-ref-x vector word)))
          (when (and (not (%tombstone-p other)) (%same-key-p table key other))
            (return (values word slot)))))
      (setq slot (logand (+ slot 1) mask)))))

(defun %try-insert (table gen key value hash address slot)
  "Add a pair of KEY, which was absent at generation GEN, and VALUE, rebuilding
TABLE first if its vector of pairs is full or not made. Return T if inserted, or
NIL if TABLE changed so the caller must re-probe."
  (unless (eql (%slot table generation) gen)
    (return-from %try-insert nil))
  (when (or (null (%slot table vector))
            (= (%slot table fill) (%limit (%slot table size))))
    (setq slot nil)
    (%rebuild table (not (null (%slot table vector))))
    (unless (eql (%slot table generation)
                 (logand (+ gen 1) most-positive-fixnum))
      (return-from %try-insert nil)))
  (let* ((index (%slot table index))
         (vector (or (%slot table vector) (%signal-changed-table)))
         (fill (%slot table fill))
         (offset (%slot table offset))
         (word (%checked-word vector offset (+ offset (* 2 fill)))))
    (%object-set-x vector word key)
    (%object-set-x vector (+ word 1) value)
    (%set-aref1 index (or slot (%empty-slot index (- (%slot table size) 1) hash)) (+ fill 1))
    (%set-slot table fill (+ fill 1))
    (%set-slot table count (+ (%slot table count) 1))
    (%bump-generation table)
    (when (and address (not (%slot table address-p)))
      ;; The index was valid at any epoch until now.
      (%set-slot table epoch (%epoch))
      (%set-slot table address-p t)
      (%register-address-table table))
    t))

(defun %string-probe (vector index mask key hash)
  "Return the word of VECTOR, the simple vector of pairs of a non-weak EQUAL
table, that holds simple string KEY (whose FNV-1a hash is HASH), or NIL and
the empty slot for it."
  (let ((slot (%home hash mask))
        (n (%byte-length key)))
    (loop
      (let ((entry (%aref1 index slot)))
        (when (eql entry 0)
          (return (values nil slot)))
        (let* ((word (%checked-word vector 1 (- (* 2 entry) 1)))
               (other (%object-ref-x vector word)))
          (when (or (eq other key)
                    (and (simple-string-p other)
                         (= (%byte-length other) n)
                         (= (%primitive 'compare-bytes key 0 n other 0 n) 0))
                    (and (non-simple-string-p other)
                         (equal key other)))
            (return word))))
      (setq slot (logand (+ slot 1) mask)))))

(defun gethash (key table &optional default)
  "Return the value of KEY in TABLE and true, or DEFAULT and NIL."
  (%check-table table)
  (when (%must-lock-p table)
    (return-from gethash (%call-locked table (lambda () (gethash key table default)))))
  (cond ((%eq-key-p table key)
         (let ((hash (%eq-hash key)))
           (loop
             (let ((vector (%prepare table)))
               (unless vector
                 (return (values default nil)))
               (let* ((gen (%slot table generation))
                      (word (%eq-probe vector (%slot table index) (- (%slot table size) 1)
                                       key hash)))
                 (when (eql (%slot table generation) gen)
                   (return (cond (word (values (%object-ref-x vector (+ word 1)) t))
                                 (t (values default nil))))))))))
        ((and (null (%slot table weakness)) (eq (%slot table kind) ':equal) (simple-string-p key))
         (let ((hash (logand (%primitive 'fnv1a-bytes key 0 (%byte-length key)) #xFFFFFFF)))
           (loop
             (let ((vector (%prepare table)))
               (unless vector
                 (return (values default nil)))
               (let* ((gen (%slot table generation))
                      (word (%string-probe vector (%slot table index) (- (%slot table size) 1)
                                           key hash)))
                 (when (eql (%slot table generation) gen)
                   (return (cond (word (values (%object-ref-x vector (+ word 1)) t))
                                 (t (values default nil))))))))))
        (t (let ((hash (%hash table key)))
             (loop
               (let ((vector (%prepare table)))
                 (unless vector
                   (return (values default nil)))
                 (let* ((gen (%slot table generation))
                        (word (%find table gen vector key hash)))
                   (when (eql (%slot table generation) gen)
                     (let ((value (and word (%object-ref-x vector (+ word 1)))))
                       (return (cond ((or (null word) (%tombstone-p value))
                                      (values default nil))
                                     (t (values value t)))))))))))))

(defun %puthash (key table value)
  (%check-table table)
  (when (%must-lock-p table)
    (return-from %puthash (%call-locked table (lambda () (%puthash key table value)))))
  (cond ((%eq-key-p table key)
         (multiple-value-bind (hash address) (%eq-hash key)
           (loop
             (let* ((vector (%prepare table))
                    (gen (%slot table generation)))
               (multiple-value-bind (word slot)
                   (and vector (%eq-probe vector (%slot table index) (- (%slot table size) 1)
                                          key hash))
                 (when (eql (%slot table generation) gen)
                   (cond (word
                          (%object-set-x vector (+ word 1) value)
                          (%bump-generation table)
                          (return value))
                         ((%try-insert table gen key value hash address slot)
                          (return value)))))))))
        ((and (null (%slot table weakness)) (eq (%slot table kind) ':equal) (simple-string-p key))
         (let ((hash (logand (%primitive 'fnv1a-bytes key 0 (%byte-length key)) #xFFFFFFF)))
           (loop
             (let* ((vector (%prepare table))
                    (gen (%slot table generation)))
               (multiple-value-bind (word slot)
                   (and vector (%string-probe vector (%slot table index) (- (%slot table size) 1)
                                              key hash))
                 (when (eql (%slot table generation) gen)
                   (cond (word
                          (%object-set-x vector (+ word 1) value)
                          (%bump-generation table)
                          (return value))
                         ((%try-insert table gen key value hash nil slot)
                          (return value)))))))))
        (t (multiple-value-bind (hash address) (%hash table key)
             (loop
               (let* ((vector (%prepare table))
                      (gen (%slot table generation)))
                 (multiple-value-bind (word slot) (and vector (%find table gen vector key hash))
                   (when (eql (%slot table generation) gen)
                     (cond (word
                            ;; A collection during %SAME-KEY-P can tombstone both words
                            ;; when an old weak value or non-EQ key dies.
                            (when (%tombstone-p (%object-ref-x vector word))
                              (%object-set-x vector word key))
                            (%object-set-x vector (+ word 1) value)
                            (%bump-generation table)
                            (return value))
                           ((%try-insert table gen key value hash address slot)
                            (return value)))))))))))

(defsetf gethash (key table &optional default) (value)
  (declare (ignore default))
  `(%puthash ,key ,table ,value))

(defun (setf gethash) (value key table &optional default)
  "Set the value of KEY in TABLE to VALUE, for code compiled before the setf
expander above."
  (declare (ignore default))
  (%puthash key table value))

(defun remhash (key table)
  "Remove the entry of KEY from TABLE, and return true if there was one."
  (%check-table table)
  (when (%must-lock-p table)
    (return-from remhash (%call-locked table (lambda () (remhash key table)))))
  (cond ((%eq-key-p table key)
         (let ((hash (%eq-hash key)))
           (loop
             (let* ((vector (%prepare table))
                    (gen (%slot table generation)))
               (unless vector
                 (return nil))
               (multiple-value-bind (word slot)
                   (%eq-probe vector (%slot table index) (- (%slot table size) 1) key hash)
                 (when (eql (%slot table generation) gen)
                   (unless word
                     (return nil))
                   (when (%try-remove table gen vector word slot)
                     (return t))))))))
        (t (let ((hash (%hash table key)))
             (loop
               (let* ((vector (%prepare table))
                      (gen (%slot table generation)))
                 (unless vector
                   (return nil))
                 (multiple-value-bind (word slot) (%find table gen vector key hash)
                   (when (eql (%slot table generation) gen)
                     (unless word
                       (return nil))
                     (when (%try-remove table gen vector word slot)
                       (return t))))))))))

(declaim (inline %shift-hole))
(defun %shift-hole (index hole pos home)
  (let ((entry (%aref1 index pos)))
    (cond ((cond ((<= hole pos) (and (< hole home) (<= home pos)))
                 (t (or (< hole home) (<= home pos))))
           hole)
          (t (%set-aref1 index hole entry)
             pos))))

(defun %try-remove (table gen vector word slot)
  "Make the pair at WORD of VECTOR, TABLE's vector of pairs, a hole, and empty
its entry SLOT of TABLE's index, moving back the entries after it that its
removal would make unreachable. Return T, or NIL without modifying TABLE if its
generation changed."
  (unless (eql (%slot table generation) gen)
    (return-from %try-remove nil))
  (let* ((index (%slot table index))
         (mask (- (%slot table size) 1))
         (offset (%slot table offset))
         (next (logand (+ slot 1) mask)))
    (cond ((or (eql (%aref1 index next) 0)
               (eq (%slot table kind) ':eq))
           (let ((hole slot))
             (loop
               (let ((entry (%aref1 index next)))
                 (when (eql entry 0)
                   (return))
                 (let* ((key (%object-ref-x vector (%checked-word vector offset (+ offset (* 2 (- entry 1))))))
                        (home (cond ((%tombstone-p key) next)
                                    (t (%home (%eq-hash key) mask)))))
                   (setq hole (%shift-hole index hole next home))))
               (setq next (logand (+ next 1) mask)))
             (%set-aref1 index hole 0)))
          (t
           (let ((h0 0) (h1 0) (h2 0) (h3 0)
                 (more '())
                 (n 0)
                 (scan next))
             (loop
               (let ((entry (%aref1 index scan)))
                 (when (eql entry 0)
                   (return))
                 (let* ((key (%object-ref-x vector (%checked-word vector offset (+ offset (* 2 (- entry 1))))))
                        (home (cond ((%tombstone-p key) scan)
                                    (t (%home (%hash table key) mask)))))
                   (unless (eql (%slot table generation) gen)
                     (return-from %try-remove nil))
                   (case n
                     ((0) (setq h0 home))
                     ((1) (setq h1 home))
                     ((2) (setq h2 home))
                     ((3) (setq h3 home))
                     (otherwise (push home more)))))
               (setq n (+ n 1)
                     scan (logand (+ scan 1) mask)))
             (when more
               (setq more (nreverse more)))
             (unless (eql (%slot table generation) gen)
               (return-from %try-remove nil))
             (let ((hole slot)
                   (pos next))
               (dotimes (i n)
                 (let ((home (case i
                               ((0) h0)
                               ((1) h1)
                               ((2) h2)
                               ((3) h3)
                               (otherwise (pop more)))))
                   (setq hole (%shift-hole index hole pos home)
                         pos (logand (+ pos 1) mask))))
               (%set-aref1 index hole 0)))))
    (%object-set-x vector word (%unbound-marker))
    (%object-set-x vector (+ word 1) nil)
    (%set-slot table count (- (%slot table count) 1))
    (%bump-generation table)
    t))

(defun clrhash (table)
  "Remove every entry of TABLE, and return it."
  (%check-table table)
  (when (%must-lock-p table)
    (return-from clrhash (%call-locked table (lambda () (clrhash table)))))
  (%set-slot table vector nil)
  (%set-slot table index nil)
  (%set-slot table fill 0)
  (%set-slot table count 0)
  (%bump-generation table)
  table)

(defun maphash (function table)
  "Call FUNCTION on the key and value of each entry of TABLE, in the order they
were added, and return NIL. FUNCTION may change the value of the entry it is
given, or remove it."
  (%check-table table)
  (when (%must-lock-p table)
    (return-from maphash (%call-locked table (lambda () (maphash function table)))))
  (let* ((vector (%prepare table))
         (offset (%slot table offset))
         (fill (cond (vector (%pairs-held vector (%slot table fill))) (t 0))))
    (dotimes (i fill nil)
      (let ((key (%object-ref-x vector (+ offset (* 2 i))))
            (value (%object-ref-x vector (+ offset (* 2 i) 1))))
        (unless (or (%unboundp key) (%tombstone-p key) (%tombstone-p value))
          (funcall function key value))))))

(defun make-load-form (object &optional environment)
  "Return the forms that make an object like OBJECT when a compiled file is
loaded: a creation form and an initialization form. Until CLOS, a hash table
is made with its entries, and another structure instance with its slots, as
by MAKE-LOAD-FORM-SAVING-SLOTS; other objects signal an error."
  (cond ((hash-table-p object)
         (let ((stores '()))
           (maphash (lambda (key value)
                      (push `(setf (gethash ',key ',object) ',value) stores))
                    object)
           (values `(make-hash-table :test ',(hash-table-test object)
                                     :size ,(hash-table-count object)
                                     :weakness ',(hash-table-weakness object)
                                     :synchronized ,(hash-table-synchronized-p object))
                   `(progn ,@(nreverse stores)))))
        ((and (layout-of object) (not (conditionp object)))
         (make-load-form-saving-slots object :environment environment))
        (t (error "~S has no load form." object))))

(defmacro with-hash-table-iterator ((name table) &body body)
  "Evaluate BODY with NAME a local macro that returns the next entry of TABLE:
true, its key, and its value, or NIL when there are no more."
  (let ((iterator (gensym "ITERATOR"))
        (body-fn (gensym "ITER-BODY")))
    `(flet ((,body-fn (,iterator)
              (macrolet ((,name () '(funcall ,iterator)))
                ,@body)))
       (declare (%trusted-dynamic-extent #',body-fn))
       (%call-with-iterator ,table #',body-fn))))

(defun %call-with-iterator (table function)
  "Call FUNCTION with a dynamic-extent iterator of TABLE, holding TABLE's lock
if it is synchronized, and return its values."
  (%check-table table)
  (cond ((%must-lock-p table)
         (flet ((locked () (%call-with-iterator table function)))
           (declare (%trusted-dynamic-extent #'locked))
           (%call-locked table #'locked)))
        (t
         (let* ((vector (%prepare table))
                (offset (%slot table offset))
                (fill (cond (vector (%pairs-held vector (%slot table fill))) (t 0)))
                (next 0))
           (flet ((step ()
                    (loop
                      (when (>= next fill)
                        (return nil))
                      (let ((key (%object-ref-x vector (+ offset (* 2 next))))
                            (value (%object-ref-x vector (+ offset (* 2 next) 1))))
                        (setq next (+ next 1))
                        (unless (or (%unboundp key) (%tombstone-p key) (%tombstone-p value))
                          (return (values t key value)))))))
             (declare (%trusted-dynamic-extent #'step))
             (funcall function #'step))))))

;;;; SXHASH

(defvar *identity-hashes* (make-hash-table :test 'eq :weakness ':key :synchronized t)
  "The hashes that SXHASH has given the objects that EQUAL compares by identity.")

(defvar *identity-hash-count* 0
  "The number of hashes that SXHASH has given objects by identity.")

(defun %identity-hash (object)
  "Return a hash of OBJECT that differs from those of most other objects and is
the same for OBJECT as long as it lives, in this world and the worlds saved
from it."
  (let ((table *identity-hashes*))
    (with-locked-hash-table (table)
      (or (gethash object table)
          (let ((count (setq *identity-hash-count* (+ *identity-hash-count* 1))))
            (setf (gethash object table)
                  (logand (ash (* (logand count #xFFFFFFF) #x9E3779B1) -28) #xFFFFFFF)))))))

(defun %sxhash (object depth)
  "Return the hash of OBJECT for EQUAL that SXHASH returns, looking DEPTH conses
deep."
  (cond ((consp object)
         (cond ((<= depth 0) 17)
               (t (%mix (%sxhash (car object) (- depth 1)) (%sxhash (cdr object) (- depth 1))))))
        ((and (%typep object ':structure) (pathnamep object))
         (let ((hash 37))
           (dotimes (i (pathname-key-length (layout-of object)) hash)
             (setq hash (%mix hash (%sxhash (%object-ref-x object (+ i 2)) (- depth 1)))))))
        (t (multiple-value-bind (hash address) (%equal-hash object depth)
             (cond (address (%identity-hash object))
                   (t hash))))))

(defun sxhash (object)
  "Return a hash code of OBJECT, a nonnegative fixnum, equal for EQUAL objects."
  (%sxhash object 4))

;;;; Saving

(defvar *address-tables* '()
  "Weak pointers to the tables that have hashed a key by address, whose indexes
therefore depend on addresses.")

(defvar *address-table-count* 0
  "About the length of *ADDRESS-TABLES*.")

(defvar *address-table-limit* 64
  "The length that *ADDRESS-TABLES* may reach before its dead weak pointers are
removed.")

(defun %prune-address-tables ()
  "Remove the dead weak pointers from *ADDRESS-TABLES*, unless another thread
changes it meanwhile."
  (let* ((old (published *address-tables*))
         (live (list-remove-if (lambda (pointer) (not (nth-value 1 (weak-pointer-value pointer))))
                               old)))
    (when (eq (%primitive 'cas-symbol-value '*address-tables* old live) old)
      (let ((count (length live)))
        (setq *address-table-count* count
              *address-table-limit* (max 64 (* 2 count)))))))

(defun %register-address-table (table)
  "Add TABLE, which has just hashed a key by address, to *ADDRESS-TABLES*."
  (let ((pointer (make-weak-pointer table)))
    (loop
      (let ((old *address-tables*))
        (when (eq (%primitive 'cas-symbol-value '*address-tables* old (cons pointer old)) old)
          (return)))))
  (when (> (setq *address-table-count* (+ *address-table-count* 1)) *address-table-limit*)
    (%prune-address-tables)))

(defun call-saving (function)
  "Collect garbage, running the finalizers of dead objects, and call FUNCTION,
which saves a world, and return its values. First, the tables that have hashed
a key by address drop their indexes, which depend on addresses, and leave
*ADDRESS-TABLES*, to which they return when they rebuild their indexes on their
next use; and while FUNCTION runs, the registry of finalizers holds only those
that are saved."
  (gc :full t)
  (dolist (pointer *address-tables*)
    (let ((table (weak-pointer-value pointer)))
      (when table
        (%set-slot table index nil)
        (%set-slot table epoch -1))))
  (setq *address-tables* '()
        *address-table-count* 0)
  (let ((all (%object-ref '*finalizers* ':symbol ':value))
        (due (%object-ref '*due-finalizers* ':symbol ':value))
        (epoch *relocation-epoch*)
        (*running-finalizers* t))
    (%object-set '*finalizers* ':symbol ':value
                 (list-remove-if (lambda (entry)
                                   (or (cdr (cdr entry))
                                       (not (nth-value 1 (weak-pointer-value (car entry))))))
                                 all))
    (%object-set '*due-finalizers* ':symbol ':value
                 (list-remove-if (lambda (entry) (cdr (cdr entry))) due))
    (setq *relocation-epoch* 0)
    (unwind-protect (funcall function)
      (setq *relocation-epoch* epoch)
      (%object-set '*due-finalizers* ':symbol ':value due)
      (%object-set '*finalizers* ':symbol ':value all))))

;;;; Coordinated global variable initialization

(defvar *global-init-table-lock* (make-lock)
  "The lock guarding *GLOBAL-INIT-LOCKS*.")

(defvar *global-init-locks* nil
  "A weak table mapping global symbols being initialized to their locks.")

(defun %global-init-lock (symbol)
  (call-with-lock *global-init-table-lock*
                  (lambda ()
                    (unless *global-init-locks*
                      (setq *global-init-locks* (make-hash-table :test 'eq :weakness ':key)))
                    (or (gethash symbol *global-init-locks*)
                        (let ((lock (make-lock)))
                          (setf (gethash symbol *global-init-locks*) lock)
                          lock)))))

(defun %coordinated-init-global (symbol thunk)
  (let ((lock (%global-init-lock symbol)))
    (call-with-lock lock
                    (lambda ()
                      (unless (boundp symbol)
                        (let ((value (funcall thunk)))
                          (%primitive 'cas-symbol-value symbol (%unbound-marker) value)))))
    (when (boundp symbol)
      (call-with-lock *global-init-table-lock*
                      (lambda ()
                        (when (and *global-init-locks*
                                   (eq (gethash symbol *global-init-locks*) lock))
                          (remhash symbol *global-init-locks*)))))))

(setq *init-global-hook* '%coordinated-init-global)

;;;; Definition source registry

(defvar *symbol-definition-sources* (make-hash-table :test 'eq :weakness ':key :synchronized t)
  "Weak table mapping a symbol to an alist of (kind . (file . position)).")

(defvar *object-definition-sources* (make-hash-table :test 'eq :weakness ':key :synchronized t)
  "Weak table mapping a defining object to (file . position) or :UNKNOWN.")

(defvar *source-file-handles* (make-hash-table :test 'equal :weakness ':value :synchronized t)
  "Weak-value table mapping a source file to its mutable (file) handle.")

(defun %global-registry (symbol)
  (%object-ref symbol ':symbol ':value))

(defun %set-global-registry (symbol value)
  (%object-set symbol ':symbol ':value value))

(defun %intern-handle (file)
  (let ((table (%global-registry '*source-file-handles*)))
    (cond ((null file) nil)
          ((null table) (cons nil nil))
          (t (with-locked-hash-table (table)
               (or (gethash file table)
                   (setf (gethash file table) (cons file nil))))))))

(defun %update-symbol-source (symbol kind file position)
  (let ((table (%global-registry '*symbol-definition-sources*)))
    (when table
      (with-locked-hash-table (table)
        (let* ((existing (gethash symbol table))
               (drop (cond ((and file (member kind '(:variable :constant :symbol-macro)))
                            '(:variable :constant :symbol-macro))
                           (t (list kind))))
               (filtered (list-remove-if (lambda (entry) (member (car entry) drop)) existing))
               (updated (cond (file (cons (cons kind (cons file position)) filtered))
                              (t filtered))))
          (cond (updated (setf (gethash symbol table) updated))
                (t (remhash symbol table))))))))

(defun %update-object-source (object value)
  (let ((table (%global-registry '*object-definition-sources*)))
    (when table
      (cond (value (setf (gethash object table) value))
            (t (remhash object table))))))

(defun %record-definition-source (target key kind file position)
  (case target
    ((:symbol) (%update-symbol-source key kind file position))
    ((:object) (%update-object-source key file))))

(defun symbol-definition-source (symbol kind)
  "Return the recorded (file . position) for SYMBOL of KIND, or NIL."
  (let ((table *symbol-definition-sources*))
    (and table (cdr (assoc kind (gethash symbol table))))))

(defun object-definition-source (object)
  "Return the recorded source entry for OBJECT and true, or NIL and NIL."
  (let ((table *object-definition-sources*))
    (cond (table (gethash object table))
          (t (values nil nil)))))

(defun clear-definition-sources ()
  "Clear all recorded symbol and object definition sources and source-file handles."
  (let ((symbols (%global-registry '*symbol-definition-sources*))
        (objects (%global-registry '*object-definition-sources*))
        (handles (%global-registry '*source-file-handles*)))
    (when symbols
      (clrhash symbols))
    (when objects
      (clrhash objects))
    (when handles
      (with-locked-hash-table (handles)
        (maphash (lambda (key handle)
                   (declare (ignore key))
                   (rplaca handle nil))
                 handles)
        (clrhash handles)))))

(defun take-definition-sources ()
  "Detach and return the global symbol, object, and source-file handle tables,
clearing live handle cells and saving their values for RESTORE-DEFINITION-SOURCES."
  (let ((symbols (%global-registry '*symbol-definition-sources*))
        (objects (%global-registry '*object-definition-sources*))
        (handles (%global-registry '*source-file-handles*))
        (saved-handles '()))
    (when handles
      (with-locked-hash-table (handles)
        (maphash (lambda (key handle)
                   (declare (ignore key))
                   (push (cons handle (car handle)) saved-handles)
                   (rplaca handle nil))
                 handles)))
    (%set-global-registry '*symbol-definition-sources* nil)
    (%set-global-registry '*object-definition-sources* nil)
    (%set-global-registry '*source-file-handles* nil)
    (values symbols objects (cons handles saved-handles))))

(defun restore-definition-sources (symbols objects handles)
  "Restore the global source tables and handle cells returned by TAKE-DEFINITION-SOURCES."
  (dolist (entry (cdr handles))
    (rplaca (car entry) (cdr entry)))
  (%set-global-registry '*symbol-definition-sources* symbols)
  (%set-global-registry '*object-definition-sources* objects)
  (%set-global-registry '*source-file-handles* (car handles)))

(defun call-with-materialized-source-files (decode thunk restore)
  "Call THUNK with cold-section source-file offsets in the global definition
source tables and handles decoded by DECODE, restoring them afterward if
RESTORE is true."
  (let ((saved '())
        (symbols (%global-registry '*symbol-definition-sources*))
        (objects (%global-registry '*object-definition-sources*))
        (handles (%global-registry '*source-file-handles*)))
    (flet ((materialize (cell)
             (when (and (consp cell) (integerp (car cell)))
               (when restore
                 (push (cons cell (car cell)) saved))
               (rplaca cell (funcall decode (car cell))))))
      (when symbols
        (with-locked-hash-table (symbols)
          (maphash (lambda (symbol alist)
                     (declare (ignore symbol))
                     (dolist (entry alist)
                       (materialize (cdr entry))))
                   symbols)))
      (when objects
        (with-locked-hash-table (objects)
          (maphash (lambda (object entry)
                     (declare (ignore object))
                     (materialize entry))
                   objects)))
      (when handles
        (with-locked-hash-table (handles)
          (maphash (lambda (key handle)
                     (declare (ignore key))
                     (materialize handle))
                   handles))))
    (unwind-protect (funcall thunk)
      (when restore
        (dolist (pair saved)
          (rplaca (car pair) (cdr pair)))))))

(defvar *documented-symbols* (make-hash-table :test 'eq :weakness ':key :synchronized t)
  "Weak table tracking symbols that hold documentation properties, including
uninterned, copied, and package-deleted symbols.")

(defun %record-documented-symbol (symbol)
  (let ((table (%global-registry '*documented-symbols*)))
    (when table
      (setf (gethash symbol table) t))))

(defun map-documented-symbols (function)
  "Call FUNCTION on each live symbol tracked in the global *DOCUMENTED-SYMBOLS*."
  (let ((table (%global-registry '*documented-symbols*)))
    (when table
      (with-locked-hash-table (table)
        (maphash (lambda (symbol present)
                   (declare (ignore present))
                   (funcall function symbol))
                 table)))))

(defun clear-documented-symbols ()
  "Clear the global weak table of documented symbols."
  (let ((table (%global-registry '*documented-symbols*)))
    (when table
      (clrhash table))))

(let ((pending-handles (reverse *pending-source-file-handles*))
      (pending (reverse *pending-definition-sources*))
      (pending-docs (reverse *pending-documented-symbols*)))
  (setq *pending-source-file-handles* '()
        *source-file-interner* '%intern-handle
        *pending-definition-sources* '()
        *definition-source-recorder* '%record-definition-source
        *pending-documented-symbols* '()
        *documented-symbol-recorder* '%record-documented-symbol)
  (dolist (handle pending-handles)
    (when (car handle)
      (setf (gethash (car handle) *source-file-handles*) handle)))
  (dolist (entry pending)
    (apply '%record-definition-source entry))
  (dolist (symbol pending-docs)
    (%record-documented-symbol symbol)))
