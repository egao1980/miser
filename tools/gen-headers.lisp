(defpackage #:miser-internal/tools/gen-headers
  (:use #:cl)
  (:local-nicknames (#:layout #:miser-internal/layout))
  (:export #:generate)
  (:documentation
   "Generate src/vm/layout.h and src/vm/opcodes.h from src/layout.lisp, and
src/vm/abi.h, the ABI fingerprint that a hash of the two gives.

Run as: sbcl --non-interactive --no-userinit --load src/layout.lisp --load tools/gen-headers.lisp"))

(in-package #:miser-internal/tools/gen-headers)

(defparameter *banner*
  "/* Generated from src/layout.lisp by tools/gen-headers.lisp. Do not edit. */")

(defun %c-name (symbol)
  "Return SYMBOL's name as an upper-case C identifier fragment."
  (substitute #\_ #\- (string-upcase (symbol-name symbol))))

(defun %c-integer (value)
  "Return VALUE as a C integer constant of the right width."
  (cond
    ((<= 0 value #x7FFFFFFF) (format nil "~D" value))
    ((<= (- #x80000000) value -1) (format nil "(~D)" value))
    ((minusp value) (format nil "(-INT64_C(~D))" (- value)))
    (t (format nil "UINT64_C(~D)" value))))

(defun %c-comment (stream text)
  "Write TEXT to STREAM as a C comment on its own lines."
  (when (search "*/" text)
    (error "Comment text contains */: ~S" text))
  (format stream "/* ~A */~%" (substitute #\Space #\Newline text)))

(defun %define (stream name value &optional doc)
  "Write a #define of NAME to VALUE, preceded by DOC if given."
  (when doc
    (%c-comment stream doc))
  (format stream "#define ~A ~A~%" name value))

(defun %write-constants (stream)
  (dolist (entry layout:*constants*)
    (destructuring-bind (name value doc) entry
      (%define stream (format nil "MISER_~A" (%c-name name)) (%c-integer value) doc))))

(defun %write-widetags (stream)
  (format stream "~%/* Widetags. */~%")
  (dolist (name layout:*widetags*)
    (%define stream (format nil "MISER_WIDETAG_~A" (%c-name name))
             (layout:widetag name)))
  (%define stream "MISER_WIDETAG_COUNT" (length layout:*widetags*))
  (format stream "#define MISER_WIDETAG_LIST(X)")
  (dolist (name layout:*widetags*)
    (format stream " \\~%    X(~A, \"~(~A~)\")" (%c-name name) name))
  (format stream "~%~%/* Type codes of objects without a header. */~%")
  (dolist (name layout:*immediate-type-codes*)
    (%define stream (format nil "MISER_TYPE_CODE_~A" (%c-name name))
             (layout:type-code name))))

(defun %object-options (entry key)
  (rest (assoc key (rest entry))))

(defun %write-object (stream entry)
  (let ((name (%c-name (first entry)))
        (info (first (%object-options entry ':info)))
        (slots (%object-options entry ':slots))
        (tail (%object-options entry ':tail))
        (special (first (%object-options entry ':special))))
    (format stream "~%/* ~(~A~)~@[: info is the ~A~]. */~%" (first entry) info)
    (when special
      (%c-comment stream special))
    (dolist (slot slots)
      (%define stream (format nil "MISER_~A_~A" name (%c-name (first slot)))
               (layout:object-slot-index (first entry) (first slot))
               (format nil "~(~A~) word" (second slot))))
    (%define stream (format nil "MISER_~A_FIXED_WORDS" name) (1+ (length slots)))
    (when tail
      (%define stream (format nil "MISER_~A_TAIL_KIND" name)
               (format nil "MISER_SLOT_~A" (%c-name (first tail))))
      (when (second tail)
        (%define stream (format nil "MISER_~A_ELEMENT_BITS" name) (second tail))))))

(defparameter *slot-kinds*
  '((:tagged . 1) (:raw . 2) (:untraced . 3) (:weak . 4))
  "The number of each kind of object word, as in the MISER_SLOT_ macros.")

(defun %slot-mask (slots kind)
  "Return a mask with bit I set for each fixed word I (from 1) of KIND among SLOTS."
  (let ((mask 0))
    (loop :for slot :in slots
          :for index :from 1
          :when (eq (second slot) kind)
            :do (setf mask (logior mask (ash 1 index))))
    mask))

(defun %write-object-list (stream)
  "Write MISER_OBJECT_LIST, which gives each widetag's layout in widetag order."
  (format stream "~%/* X(NAME, fixed words, tagged word mask, weak word mask, tail kind, tail bits): ~
                    bit I of a mask is word I; tail kind 0 means no tail. */~%")
  (format stream "#define MISER_OBJECT_LIST(X)")
  (dolist (name layout:*widetags*)
    (let* ((entry (or (assoc name layout:*objects*)
                      (error "No layout for widetag ~S" name)))
           (slots (%object-options entry ':slots))
           (tail (%object-options entry ':tail)))
      (format stream " \\~%    X(~A, ~D, 0x~X, 0x~X, ~D, ~D)"
              (%c-name name) (1+ (length slots))
              (%slot-mask slots ':tagged) (%slot-mask slots ':weak)
              (if tail (cdr (assoc (first tail) *slot-kinds*)) 0)
              (cond ((null tail) 0) ((second tail)) (t 64)))))
  (terpri stream))

(defun %write-objects (stream)
  (format stream "~%/* Kinds of object words. */~%")
  (dolist (kind *slot-kinds*)
    (%define stream (format nil "MISER_SLOT_~A" (%c-name (car kind))) (cdr kind)))
  (dolist (entry layout:*objects*)
    (%write-object stream entry))
  (%write-object-list stream))

(defun %write-name-list (stream macro entries)
  "Write MACRO as an X-macro over ENTRIES, lists of a name and its arguments."
  (format stream "~%/* X(NAME, \"name\", number of arguments) */~%#define ~A(X)" macro)
  (dolist (entry entries)
    (format stream " \\~%    X(~A, \"~(~A~)\", ~D)"
            (%c-name (first entry)) (first entry) (length (second entry))))
  (terpri stream))

(defun %write-numbered (stream title prefix entries)
  "Write a #define numbering each of ENTRIES, lists headed by a name."
  (format stream "~%/* ~A. */~%" title)
  (let ((number 0))
    (dolist (entry entries)
      (%define stream (format nil "~A_~A" prefix (%c-name (first entry))) number
               (car (last entry)))
      (incf number))
    (%define stream (format nil "~A_COUNT" prefix) number)))

(defun %write-traps-and-primitives (stream)
  (%write-numbered stream "Traps" "MISER_TRAP" layout:*traps*)
  (dolist (entry layout:*traps*)
    (%define stream (format nil "MISER_TRAP_~A_ARGS" (%c-name (first entry)))
             (length (second entry))))
  (%write-name-list stream "MISER_TRAP_LIST" layout:*traps*)
  (%write-numbered stream "Primitives" "MISER_PRIM" layout:*primitives*)
  (dolist (entry layout:*primitives*)
    (%define stream (format nil "MISER_PRIM_~A_ARGS" (%c-name (first entry)))
             (length (second entry))))
  (%write-name-list stream "MISER_PRIMITIVE_LIST" layout:*primitives*))

(defun %write-layout-header (stream)
  (format stream "~A~%~%#ifndef MISER_LAYOUT_H~%#define MISER_LAYOUT_H~%~%" *banner*)
  (format stream "#include <stdint.h>~%~%")
  (%write-constants stream)
  (%write-widetags stream)
  (%write-objects stream)
  (%write-numbered stream "Type classes" "MISER_CLASS" layout:*type-classes*)
  (%write-traps-and-primitives stream)
  (%write-numbered stream "Image roots" "MISER_ROOT" layout:*roots*)
  (%write-numbered stream "Image header words" "MISER_IMAGE_HEADER" layout:*image-header*)
  (format stream "~%#endif~%"))

(defparameter *operand-letters*
  '((layout::reg . #\r) (layout::reg16 . #\R) (layout::regs4 . #\d) (layout::const . #\k)
    (layout::const16 . #\K) (layout::count . #\n) (layout::count16 . #\N) (layout::imm8 . #\i)
    (layout::jump8 . #\j) (layout::jump32 . #\J) (layout::class . #\c)
    (layout::widetag . #\w) (layout::prim . #\p))
  "The letter that stands for each operand kind in an opcode's format string.")

(defun %operand-letter (kind)
  (or (cdr (assoc kind *operand-letters*))
      (error "No letter for operand kind ~S" kind)))

(defun %opcode-format (operands)
  (map 'string '%operand-letter operands))

(defun %opcode-length (operands)
  (1+ (reduce '+ operands :key 'layout:operand-kind-bytes)))

(defun %write-opcodes-header (stream)
  (format stream "~A~%~%#ifndef MISER_OPCODES_H~%#define MISER_OPCODES_H~%~%" *banner*)
  (%c-comment stream
              "Operand letters: r register, R wide register, d packed register pair, k constant, K wide constant, n count, N wide count, i signed byte, j 8-bit jump, J 32-bit jump, c type class, w widetag, p primitive.")
  (dolist (entry layout:*opcodes*)
    (%define stream (format nil "MISER_OP_~A" (%c-name (first entry)))
             (layout:opcode (first entry)) (third entry)))
  (%define stream "MISER_OP_COUNT" (length layout:*opcodes*))
  (format stream "~%/* X(NAME, number, \"operand letters\", length in bytes) */~%")
  (format stream "#define MISER_OPCODE_LIST(X)")
  (dolist (entry layout:*opcodes*)
    (format stream " \\~%    X(~A, ~D, \"~A\", ~D)"
            (%c-name (first entry)) (layout:opcode (first entry))
            (%opcode-format (second entry)) (%opcode-length (second entry))))
  (format stream "~%~%#endif~%"))

(defun %write-file (path writer)
  (with-open-file (stream path :direction ':output :if-exists ':supersede
                               :external-format ':utf-8)
    (funcall writer stream))
  (format t "wrote ~A~%" (enough-namestring path)))

(defun %fnv-1a-64 (paths)
  "Return the 64-bit FNV-1a hash of the bytes of the files at PATHS, in order."
  (let ((hash #xCBF29CE484222325))
    (dolist (path paths hash)
      (with-open-file (stream path :element-type '(unsigned-byte 8))
        (loop :for byte := (read-byte stream nil nil)
              :while byte
              :do (setf hash (ldb (byte 64 0) (* (logxor hash byte) #x100000001B3))))))))

(defun %write-abi-header (stream fingerprint)
  (format stream "~A~%~%#ifndef MISER_ABI_H~%#define MISER_ABI_H~%~%" *banner*)
  (%define stream "MISER_ABI_FINGERPRINT" (format nil "UINT64_C(0x~16,'0X)" fingerprint)
           "The ABI fingerprint: the 64-bit FNV-1a hash of layout.h and then opcodes.h, which every image header carries.")
  (format stream "~%#endif~%"))

(defun generate (root)
  "Write src/vm/layout.h, src/vm/opcodes.h, and src/vm/abi.h, which holds their
fingerprint, under the repository directory ROOT."
  (let ((layout (merge-pathnames "src/vm/layout.h" root))
        (opcodes (merge-pathnames "src/vm/opcodes.h" root)))
    (%write-file layout '%write-layout-header)
    (%write-file opcodes '%write-opcodes-header)
    (let ((fingerprint (%fnv-1a-64 (list layout opcodes))))
      (%write-file (merge-pathnames "src/vm/abi.h" root)
                   (lambda (stream) (%write-abi-header stream fingerprint))))))

(defun %main ()
  (let ((root (merge-pathnames "../" (make-pathname :name nil :type nil
                                                    :defaults *load-truename*))))
    (generate (truename root))))

(%main)
