(defpackage #:miser-internal/compiler/disassemble
  (:use #:cl)
  (:local-nicknames (#:target #:miser-internal/compiler/target))
  (:export
   #:decode)
  (:documentation
   "The disassembler: bytecode back to instructions, for tests, debugging, and
the image validator."))

(in-package #:miser-internal/compiler/disassemble)

(defun %read-operand (bytecode offset kind)
  "Return the operand of KIND at OFFSET in BYTECODE."
  (let* ((size (target:operand-size kind))
         (value 0))
    (when (> (+ offset size) (length bytecode))
      (error "Truncated operand at ~D." offset))
    (dotimes (i size)
      (setf value (logior value (ash (aref bytecode (+ offset i)) (* 8 i)))))
    (cond ((and (target:operand-signed-p kind) (logbitp (1- (* 8 size)) value))
           (- value (ash 1 (* 8 size))))
          (t value))))

(defun decode (bytecode)
  "Return the instructions of BYTECODE, a vector of octets, as a list of
(offset opcode operand...), with jump operands as absolute offsets and
compact register transfers expanded to their explicit register operands."
  (let ((offset 0)
        (instructions '()))
    (loop
      (unless (< offset (length bytecode))
        (return (nreverse instructions)))
      (let* ((start offset)
             (number (aref bytecode offset))
             (name (or (target:opcode-name number)
                       (error "Invalid opcode ~D at ~D." (aref bytecode offset) offset)))
             (kinds (target:opcode-operands name))
             (operands '()))
        (incf offset)
        (dolist (kind kinds)
          (push (%read-operand bytecode offset kind) operands)
          (incf offset (target:operand-size kind)))
        (cond ((<= 0 (- number target:+short-store-base+) 15)
               (push (list start ':sta (- number target:+short-store-base+)) instructions))
              ((member name '(:move4 :stld4))
               (let ((pair (first operands)))
                 (push (list start (if (eq name ':move4) ':move ':stld)
                             (logand pair 15) (ash pair -4))
                       instructions)))
              (t (push (list* start name (mapcar (lambda (kind operand)
                                                   (cond ((target:jump-operand-p kind)
                                                          (+ offset operand))
                                                         (t operand)))
                                                 kinds (nreverse operands)))
                       instructions)))))))
