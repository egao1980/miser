(defpackage #:miser-internal/numbers/bits
  (:use #:cl)
  (:local-nicknames (#:rep #:miser-internal/numbers/representation)
                    (#:ar #:miser-internal/numbers/arithmetic)
                    (#:prim #:miser-internal/kernel/primitives))
  (:documentation
   "Infinite two's-complement integer logic and byte fields. A byte specifier
is a cons of nonnegative size and position; empty fields never allocate masks."))

(in-package #:miser-internal/numbers/bits)

(defun ash (integer count)
  "Arithmetically shift INTEGER by the signed integer COUNT."
  (rep:i-ash integer count))

(defun logcount (integer)
  "Count the set bits, or the zero bits when INTEGER is negative."
  (prim:%primitive 'integer-logcount integer))

(defun lognot (integer)
  "Complement every bit of INTEGER."
  (prim:%primitive 'integer-lognot integer))

(defun %fold (op integers identity)
  (cond ((null integers) identity)
        (t (let ((result (rep:check-integer (car integers))))
             (dolist (x (cdr integers) result)
               (setq result
                     (case op
                       ((:and) (prim:%primitive 'integer-logand result x))
                       ((:ior) (prim:%primitive 'integer-logior result x))
                       ((:xor) (prim:%primitive 'integer-logxor result x))
                       (otherwise (lognot (prim:%primitive 'integer-logxor result x))))))))))

(defun logand (&rest integers)
  "Return the bitwise intersection, or -1 with no arguments."
  (%fold ':and integers -1))

(defun logior (&rest integers)
  "Return the bitwise union, or zero with no arguments."
  (%fold ':ior integers 0))

(defun logxor (&rest integers)
  "Return the bitwise exclusive or, or zero with no arguments."
  (%fold ':xor integers 0))

(defun logeqv (&rest integers)
  "Return the bitwise equivalence, or -1 with no arguments."
  (%fold ':eqv integers -1))

(defun lognand (a b)
  "Return the complement of the bitwise intersection."
  (lognot (logand a b)))

(defun lognor (a b)
  "Return the complement of the bitwise union."
  (lognot (logior a b)))

(declaim (inline logandc1 logandc2 logorc1 logorc2))

(defun logandc1 (a b)
  "Return the intersection of complemented A and B."
  (logand (lognot a) b))

(defun logandc2 (a b)
  "Return the intersection of A and complemented B."
  (logand a (lognot b)))

(defun logorc1 (a b)
  "Return the union of complemented A and B."
  (logior (lognot a) b))

(defun logorc2 (a b)
  "Return the union of A and complemented B."
  (logior a (lognot b)))

(defun logtest (a b)
  "Return true if A and B have any set bits in common."
  (not (eql (logand a b) 0)))

(defun %nonnegative (integer)
  (rep:check-integer integer)
  (when (minusp integer)
    (error 'type-error :datum integer :expected-type '(integer 0 *)))
  integer)

(defun logbitp (index integer)
  "Test bit INDEX, including sign-extension bits."
  (%nonnegative index)
  (not (eql 0 (cond ((and (prim:%typep index ':fixnum) (not (prim:%typep integer ':fixnum)))
                     (prim:%primitive 'integer-field integer 1 index))
                    (t (logand (ash integer (- index)) 1))))))

(defun boole (operation a b)
  "Apply one of the sixteen BOOLE bitwise operations to integers A and B."
  (rep:check-integer a)
  (rep:check-integer b)
  (case operation
    ((0) 0) ((1) -1) ((2) a) ((3) b) ((4) (lognot a)) ((5) (lognot b))
    ((6) (logand a b)) ((7) (logior a b)) ((8) (logxor a b)) ((9) (logeqv a b))
    ((10) (lognand a b)) ((11) (lognor a b))
    ((12) (logandc1 a b)) ((13) (logandc2 a b))
    ((14) (logorc1 a b)) ((15) (logorc2 a b))
    (otherwise (error 'type-error :datum operation :expected-type '(integer 0 15)))))

(defun byte (size position)
  "Construct a byte specifier with nonnegative SIZE and POSITION."
  (cons (%nonnegative size) (%nonnegative position)))

(defun %byte (specifier)
  (unless (and (consp specifier) (integerp (car specifier)) (integerp (cdr specifier))
               (not (minusp (car specifier))) (not (minusp (cdr specifier))))
    (error 'type-error :datum specifier
           :expected-type '(cons (integer 0 *) (integer 0 *))))
  (values (car specifier) (cdr specifier)))

(defun byte-size (specifier)
  "Return a byte specifier's size."
  (values (%byte specifier)))

(defun byte-position (specifier)
  "Return a byte specifier's position."
  (multiple-value-bind (size position) (%byte specifier)
    (declare (ignore size))
    position))

(defun ldb (bytespec integer)
  "Extract an unsigned byte from INTEGER."
  (rep:check-integer integer)
  (multiple-value-bind (size position) (%byte bytespec)
    (cond ((and (prim:%typep size ':fixnum) (prim:%typep position ':fixnum))
           (prim:%primitive 'integer-field integer size position))
          (t (let ((shifted (ash integer (- position))))
               (cond ((eql size 0) 0)
                     ((and (not (minusp shifted)) (>= size (integer-length shifted))) shifted)
                     (t (logand shifted (1- (ash 1 size))))))))))

(defun ldb-test (bytespec integer)
  "Test a byte without constructing an unbounded mask for a negative integer."
  (rep:check-integer integer)
  (multiple-value-bind (size position) (%byte bytespec)
    (let ((shifted (ash integer (- position))))
      (cond ((eql size 0) nil)
            ((and (minusp shifted) (> size (integer-length shifted))) t)
            (t (not (eql (ldb (byte size 0) shifted) 0)))))))

(defun mask-field (bytespec integer)
  "Extract a field without shifting its bits down."
  (ash (ldb bytespec integer) (byte-position bytespec)))

(defun dpb (newbyte bytespec integer)
  "Replace INTEGER's byte with the low bits of NEWBYTE."
  (rep:check-integer newbyte)
  (rep:check-integer integer)
  (multiple-value-bind (size position) (%byte bytespec)
    (cond ((eql size 0) integer)
          (t (logxor integer
                     (ash (logxor (ldb bytespec integer) (ldb (byte size 0) newbyte))
                          position))))))

(defun deposit-field (newbyte bytespec integer)
  "Replace INTEGER's field with the corresponding bits of NEWBYTE."
  (dpb (ldb bytespec newbyte) bytespec integer))
