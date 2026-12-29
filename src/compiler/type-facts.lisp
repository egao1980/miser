(defpackage #:miser-internal/compiler/type-facts
  (:use #:cl #:miser-internal/kernel/widetags)
  (:import-from #:miser-ext #:defglobal)
  (:import-from #:miser-internal/types/deftype #:known-vector-widetag)
  (:local-nicknames (#:target #:miser-internal/compiler/target))
  (:export
   #:checked-kind #:constant-kind #:vector-kind #:element-kind
   #:*vector-types* #:direct-vector-p #:identity-kind-p #:refinement #:common-kind
   #:checked-instance #:checked-instance-p
   #:register-fact #:assign)
  (:documentation
   "A kind describes a Lisp value on normal completion, not the tag or
storage selected by the VM. NIL means unknown. A check can establish
a kind, but the reverse need not hold: :FIXNUM covers many integer
types, and :FIXNUM-VECTOR covers several storage formats. A kind is a
keyword, or for a structure instance the list of the structures that
STRUCT-REF or STRUCT-SET has accepted it as."))

(in-package #:miser-internal/compiler/type-facts)

(defglobal *small-vectors*
  (loop :for (kind type) :in '((:u8-vector (unsigned-byte 8)) (:s8-vector (signed-byte 8))
                               (:u16-vector (unsigned-byte 16)) (:s16-vector (signed-byte 16))
                               (:u32-vector (unsigned-byte 32)) (:s32-vector (signed-byte 32)))
        :collect (list kind `(simple-array ,type (*)) (known-vector-widetag type)))
  "Integer vector formats with distinct type tests but fixnum elements.")

(defglobal *vector-types*
  `((:simple-string simple-string #.+widetag-string+)
    (:simple-vector simple-vector #.+widetag-simple-vector+)
    (:simple-bit-vector simple-bit-vector #.+widetag-bit-vector+)
    (:single-float-vector (simple-array single-float (*)) #.+widetag-single-float-vector+)
    (:double-float-vector (simple-array double-float (*)) #.+widetag-double-float-vector+)
    (:s64-vector (simple-array (signed-byte 64) (*)) #.+widetag-s64-vector+)
    (:u64-vector (simple-array (unsigned-byte 64) (*)) #.+widetag-u64-vector+)
    ,@*small-vectors*
    (:fixnum-vector (or ,@(mapcar 'second *small-vectors*)) ,@(mapcar 'third *small-vectors*)))
  "Each direct vector kind, its Lisp type and the widetags it covers.
The last entry is the common kind at a join, not a storage format.")

(defun vector-kind (widetag)
  (first (find widetag *vector-types* :key 'third)))

(defun %small-vector-p (kind)
  (or (eq kind ':fixnum-vector) (assoc kind *small-vectors*)))

(defun checked-instance (name known)
  "The kind of a value that STRUCT-REF or STRUCT-SET has accepted as an
instance of the structure NAME, and whose kind was KNOWN before."
  (cons name (and (consp known) known)))

(defun checked-instance-p (known name)
  "True if KNOWN is the kind of a value accepted as an instance of the
structure NAME."
  (and (consp known) (member name known) t))

(defun common-kind (a b)
  "Keep the exact storage format until a join forces us to forget it.
An instance stays one of the structures that both paths accepted it as.
A is the result when it says no more than B."
  (cond ((eq a b) a)
        ((and (consp a) (consp b))
         (if (subsetp a b) a (intersection a b)))
        ((and a b (%small-vector-p a) (%small-vector-p b)) ':fixnum-vector)))

(defun element-kind (vector)
  (case vector
    ((:simple-string) ':character)
    ((:double-float-vector) ':double-float)
    ((:single-float-vector) ':single-float)
    ((:s64-vector) ':s64)
    ((:u64-vector) ':u64)
    ((:simple-bit-vector) ':fixnum)
    (otherwise (when (%small-vector-p vector) ':fixnum))))

(defun direct-vector-p (kind)
  "Only data vectors, never a header with a fill pointer or displacement."
  (assoc kind *vector-types*))

(defun identity-kind-p (kind)
  "True when EQL with an operand of KIND is word equality. Doubles
and full-width integers can have distinct boxes with equal contents."
  (and kind
       (or (member kind '(:fixnum :single-float :character :symbol :null :cons :list :function :string))
           (direct-vector-p kind))))

(defun %compound-kind (type)
  (case (car type)
    ((simple-string simple-base-string simple-vector simple-bit-vector)
     (when (null (cddr type))
       (case (car type)
         ((simple-vector) ':simple-vector)
         ((simple-bit-vector) ':simple-bit-vector)
         (otherwise ':simple-string))))
    ((simple-array)
     (when (and (consp (cddr type)) (null (cdddr type)))
       (let ((dims (third type)))
         (when (or (eql dims 1) (and (consp dims) (null (cdr dims))))
           (vector-kind (known-vector-widetag (second type)))))))
    ((integer)
     (when (and (consp (cddr type)) (null (cdddr type))
                (typep (second type) 'fixnum) (typep (third type) 'fixnum))
       ':fixnum))
    ((signed-byte unsigned-byte)
     (when (and (null (cddr type)) (integerp (second type))
                (<= 1 (second type) (+ (integer-length most-positive-fixnum)
                                       (if (eq (car type) 'signed-byte) 1 0))))
       ':fixnum))))

(defun checked-kind (type check)
  "The fact supplied by a successful CHECK of TYPE, or NIL."
  (case check
    ((:fixnum :u8 :u16 :u32) ':fixnum)
    ((:s64 :u64 :integer :single-float :double-float :number :symbol :cons :list :null :function
      :character :simple-string :simple-vector :u8-vector) check)
    (otherwise
     (case type
       ((base-char standard-char) ':character)
       ((simple-base-string) ':simple-string)
       ((simple-bit-vector) ':simple-bit-vector)
       ((string base-string) ':string)
       ((float) ':float)
       (otherwise (when (and (consp type) (listp (cdr type))) (%compound-kind type)))))))

(defun constant-kind (value)
  (typecase value
    (null ':null)
    (fixnum ':fixnum)
    ((signed-byte 64) ':s64)
    ((unsigned-byte 64) ':u64)
    (integer ':integer)
    (single-float ':single-float)
    (double-float ':double-float)
    (character ':character)
    (simple-string ':simple-string)
    (simple-vector ':simple-vector)
    (simple-bit-vector ':simple-bit-vector)
    (symbol ':symbol)))

(defun refinement (known class)
  "The new kind from a successful class test, unless KNOWN is more specific,
as when INTEGERP tests a known fixnum."
  (let ((kind (checked-kind nil class)))
    (when (and kind (not (eq known kind))
               (not (and known (target:subclass-p known class))))
      kind)))

(declaim (inline register-fact))

(defun register-fact (register facts)
  (cdr (assoc register facts)))

(defun assign (register fact facts)
  "Return FACTS with REGISTER assigned FACT. Label entries share the list."
  (let ((old (assoc register facts)))
    (cond ((eq fact (cdr old)) facts)
          (t (let ((rest (if old (remove old facts) facts)))
               (if fact (acons register fact rest) rest))))))
