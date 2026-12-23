(load "src/build-order.lisp")
(load "src/bootstrap/host.lisp")
(miser-internal/bootstrap/host:load-cross-compiler)
(load "tests/xc/image.lisp")

(defpackage #:miser-internal/tools/bytecode-profile
  (:use #:cl)
  (:local-nicknames (#:image #:miser-internal/tests/xc/image)
                    (#:genesis #:miser-internal/bootstrap/genesis)
                    (#:target #:miser-internal/compiler/target)
                    (#:disassemble #:miser-internal/compiler/disassemble))
  (:documentation
   "From the repository root, after make release:
  sbcl --script tools/bytecode-profile.lisp [world.mir]
  ccl --no-init --batch --load tools/bytecode-profile.lisp --eval '(quit)' [-- world.mir]

Print one plist measuring the saved world (default build/miser.mir), not
a run of it. Report frame sizes and instruction bytes before and after
word padding, rounding each template separately. Template bytes include
the header, fixed slots, constants and padded instructions.

Opcode rows are (encoded name, count, bytes). Histograms are (value count)
pairs, with expanded operands grouped by kind. A jump value is an inclusive range
of signed byte displacements from the instruction end. Pairs and triples
are the 20 most frequent overlapping decoded sequences within templates."))

(in-package #:miser-internal/tools/bytecode-profile)

(defun entries (table)
  (loop :for key :being :the :hash-keys :of table :using (hash-value value)
        :collect (list key value)))

(defun histogram (table)
  (sort (entries table) '< :key (lambda (row)
                                  (let ((value (first row)))
                                    (if (consp value) (first value) value)))))

(defun ranked (table &optional (limit (hash-table-count table)))
  (let ((rows (sort (entries table)
                    (lambda (a b)
                      (if (= (second a) (second b))
                          (string< (prin1-to-string (first a)) (prin1-to-string (first b)))
                          (> (second a) (second b)))))))
    (subseq rows 0 (min limit (length rows)))))

(defun jump-range (distance)
  ;; Split at signed encoding boundaries, notably -128 and 128.
  (let ((limit (ash 1 (integer-length distance))))
    (if (minusp distance)
        (list (- limit) (lognot (floor limit 2)))
        (list (floor limit 2) (1- limit)))))

(defun count-instructions (code opcodes operands pairs triples)
  (loop :for ((pc op . args) (nil next) (nil after)) :on (disassemble:decode code)
        :do (incf (gethash (target:opcode-name (aref code pc)) opcodes 0))
            (when next (incf (gethash (list op next) pairs 0)))
            (when after (incf (gethash (list op next after) triples 0)))
            (loop :for kind :in (target:opcode-operands op)
                  :for arg :in args
                  :for counts := (or (gethash kind operands)
                                     (setf (gethash kind operands) (make-hash-table :test 'equal)))
                  :for value := (if (target:jump-operand-p kind)
                                    (jump-range (- arg pc (target:opcode-size op)))
                                    arg)
                  :do (incf (gethash value counts 0)))))

(defun profile-world (path)
  (let* ((world (image:read-world path))
         (objects (image::world-objects world))
         (word-bytes (genesis:layout-constant ':word-bytes))
         (frame-slot (target:slot-index ':template ':frame-size))
         (templates 0) (closures 0) (template-bytes 0) (closure-bytes 0)
         (instruction-bytes 0) (rounded-bytes 0) (constants 0)
         (frames (make-hash-table)) (opcodes (make-hash-table)) (operands (make-hash-table))
         (pairs (make-hash-table :test 'equal)) (triples (make-hash-table :test 'equal)))
    (image::%check-header world)
    (image::%scan-objects world)
    (loop :for index :being :the :hash-keys :of (image::world-starts world)
          :for header := (svref objects index)
          :for type := (image::%widetag-name (image::%header-field header ':widetag))
          :when (member type '(:template :closure))
            :do (let ((size (* word-bytes (image::%object-size world index type header))))
                  (case type
                    ((:closure)
                     (incf closures)
                     (incf closure-bytes size))
                    ((:template)
                     (let ((code (image::%bytecode world index))
                           (frame (image::%fixnum-value (svref objects (+ index frame-slot)) index)))
                       (incf templates)
                       (incf template-bytes size)
                       (incf constants (image::%header-field header ':info))
                       (incf instruction-bytes (length code))
                       (incf rounded-bytes (* word-bytes (ceiling (length code) word-bytes)))
                       (incf (gethash frame frames 0))
                       (count-instructions code opcodes operands pairs triples))))))
    (list ':templates templates ':closures closures
          ':instructions (loop :for n :being :the :hash-values :of opcodes :sum n)
          ':instruction-bytes instruction-bytes ':rounded-instruction-bytes rounded-bytes
          ':constant-slots constants ':constant-bytes (* word-bytes constants)
          ':template-bytes template-bytes ':closure-bytes closure-bytes
          ':frame-sizes (histogram frames)
          ':opcodes (loop :for (op n) :in (ranked opcodes)
                          :collect (list op n (* n (target:opcode-size op))))
          ':operands (loop :for (kind counts) :in (sort (entries operands) 'string< :key 'first)
                           :collect (list kind (histogram counts)))
          ':pairs (ranked pairs 20) ':triples (ranked triples 20))))

(destructuring-bind (&optional (path "build/miser.mir"))
    #+sbcl (rest sb-ext:*posix-argv*)
    #+ccl (rest (member "--" ccl:*command-line-argument-list* :test 'string=))
    #-(or sbcl ccl) nil
  (write (profile-world path) :pretty t :right-margin 100)
  (terpri))
