(defpackage #:miser-internal/numbers/random
  (:use #:cl)
  (:local-nicknames (#:rep #:miser-internal/numbers/representation)
                    (#:bits #:miser-internal/numbers/bits)
                    (#:real #:miser-internal/numbers/real)
                    (#:prim #:miser-internal/kernel/primitives))
  (:documentation
   "A small xoshiro128** random generator. The transition and scrambler follow
Blackman and Vigna's published description, https://prng.di.unimi.it/,
with the state in four 32-bit fixnum slots. Not cryptographic.
Bounded integers use rejection rather than a biased modulus."))

(in-package #:miser-internal/numbers/random)

(defstruct (random-state (:constructor %make-state)
                         (:copier %copy-state)
                         (:predicate random-state-p)
                         (:conc-name %state-))
  "The four-word state of the xoshiro128** generator."
  (a 1) (b 2) (c 3) (d 4))

(declaim (special *random-state*))

(defun %rotate (word count)
  (logand #xffffffff (logior (ash word count) (ash word (- count 32)))))

(defun %next (state)
  (let* ((a (%state-a state)) (b (%state-b state))
         (c (%state-c state)) (d (%state-d state))
         (result (logand #xffffffff (* 9 (%rotate (logand #xffffffff (* b 5)) 7))))
         (shifted (logand #xffffffff (ash b 9))))
    (setq c (logxor c a) d (logxor d b)
          b (logxor b c) a (logxor a d) c (logxor c shifted))
    (setf (%state-a state) a (%state-b state) b
          (%state-c state) c (%state-d state) (%rotate d 11))
    result))

(defun %ensure-seeded (state)
  "Seed STATE from the operating system on first use, so that saving an unused
default state saves no seed."
  (unless (%state-a state)
    (let ((bytes (miser-sys:os-random-bytes 16)))
      (flet ((word (index)
               (let ((word 0))
                 (dotimes (i 4 word)
                   (setq word (logior (ash word 8) (aref bytes (+ index i))))))))
        ;; The generator needs a word that is not zero. A is last: it marks
        ;; the state as seeded for other threads.
        (setf (%state-b state) (logior (word 4) 1)
              (%state-c state) (word 8)
              (%state-d state) (word 12)
              (%state-a state) (word 0)))))
  state)

(defun make-random-state (&optional (state *random-state*))
  "Copy STATE, copy the default for NIL, or make a freshly seeded state for T."
  (cond ((null state) (%copy-state (%ensure-seeded *random-state*)))
        ((eq state t) (%ensure-seeded (%make-state :a nil)))
        ((random-state-p state) (%copy-state (%ensure-seeded state)))
        (t (error 'type-error :datum state :expected-type '(or random-state (member nil t))))))

(defvar *random-state* (%make-state :a nil)
  "The default random state, seeded on its first draw or copy.")

(defun %random-bits (count state)
  (let ((result 0))
    (loop
      (when (eql count 0) (return result))
      (let ((take (min count 32)))
        (setq result (logior (ash result take) (ash (%next state) (- take 32)))
              count (- count take))))))

(defun random (limit &optional (state *random-state*))
  "Return a uniform pseudorandom number at least zero and strictly below LIMIT."
  (unless (random-state-p state)
    (error 'type-error :datum state :expected-type 'random-state))
  (unless (and (realp limit) (plusp limit)
               (or (integerp limit) (and (floatp limit) (< (rep:float-category limit) 3))))
    (error 'type-error :datum limit :expected-type '(or (integer 1 *) (float (0.0) *))))
  (%ensure-seeded state)
  (cond ((integerp limit)
         (let ((bits (integer-length (1- limit))))
           (loop
             (let ((candidate (%random-bits bits state)))
               (when (< candidate limit) (return candidate))))))
        (t (let ((precision (float-digits limit)))
             (loop
               (let* ((bits (%random-bits precision state))
                      (fraction (scale-float (float bits limit) (- precision)))
                      (candidate (prim:%primitive 'float-multiply limit fraction)))
                 (when (< candidate limit) (return candidate))))))))
