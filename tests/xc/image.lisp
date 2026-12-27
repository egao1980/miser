(defpackage #:miser-internal/tests/xc/image
  (:use #:cl)
  (:local-nicknames (#:layout #:miser-internal/layout)
                    (#:target #:miser-internal/compiler/target)
                    (#:disassemble #:miser-internal/compiler/disassemble)
                    (#:tape #:miser-internal/compiler/tape)
                    (#:load #:miser-internal/compiler/load)
                    (#:genesis #:miser-internal/bootstrap/genesis))
  (:export
   #:read-world
   #:validate-world)
  (:documentation
   "Reading and validating world files, for the tests of genesis.

READ-WORLD parses a world file. VALIDATE-WORLD checks it against
src/layout.lisp: the header, every object's header and size, every tagged
word of every object and cons, the object-start table, the roots, the names
and hashes of symbols, the encoding of strings, and the bytecode of
templates. It signals an error at the first problem and otherwise returns a
summary."))

(in-package #:miser-internal/tests/xc/image)

(defun %keyword (symbol)
  (intern (symbol-name symbol) '#:keyword))

(defun %widetag-name (number)
  "Return the name of the widetag NUMBER, as a keyword, or NIL."
  (and (<= 1 number (length layout:*widetags*))
       (%keyword (nth (1- number) layout:*widetags*))))

(defun %root-names ()
  "Return the names of the image roots, as keywords, in order."
  (mapcar (lambda (entry) (%keyword (first entry))) layout:*roots*))

(defun %object-layout (name)
  "Return the layout of the object type NAME, a widetag, as a plist with the
keys :slots, a list of (slot kind) with keywords, and :tail, (kind bits) or NIL."
  (let ((entry (find (symbol-name name) layout:*objects*
                     :key (lambda (entry) (symbol-name (first entry))) :test 'string=)))
    (flet ((option (key)
             (rest (find key (rest entry) :key 'first))))
      (list ':slots (mapcar (lambda (slot) (list (%keyword (first slot)) (second slot)))
                            (option ':slots))
            ':tail (option ':tail)))))

(defstruct (world (:constructor %make-world))
  "A world file: its header, its object and cons segments as vectors of words,
its object-start table, and its cold section as octets."
  header base objects conses conses-address cards cold (starts (make-hash-table)))

(defun %words (bytes start count)
  (let ((words (make-array count)))
    (dotimes (i count words)
      (let ((word 0))
        (dotimes (j 8)
          (setf word (logior word (ash (aref bytes (+ start (* 8 i) j)) (* 8 j)))))
        (setf (svref words i) word)))))

(defun world-header-field (world name)
  "Return the header field NAME of WORLD."
  (svref (world-header world) (genesis:image-header-index name)))

(defun read-world (path)
  "Read the world file at PATH."
  (let* ((bytes (with-open-file (stream path :element-type '(unsigned-byte 8))
                  (let ((bytes (make-array (file-length stream) :element-type '(unsigned-byte 8))))
                    (read-sequence bytes stream)
                    bytes)))
         (header-words (genesis:layout-constant ':image-header-words))
         (world (%make-world :header (%words bytes 0 header-words))))
    (flet ((field (name) (world-header-field world name)))
      (unless (= (field ':magic) (genesis:layout-constant ':image-magic))
        (error "~A is not a world file." path))
      (unless (<= (+ (field ':cold-file-offset) (field ':cold-bytes)) (length bytes))
        (error "~A is truncated." path))
      (setf (world-base world) (field ':preferred-base)
            (world-cold world) (subseq bytes (field ':cold-file-offset)
                                       (+ (field ':cold-file-offset) (field ':cold-bytes)))
            (world-objects world) (%words bytes (field ':objects-file-offset)
                                          (floor (field ':objects-bytes) 8))
            (world-conses-address world) (+ (field ':preferred-base) (field ':conses-offset))
            (world-conses world) (%words bytes
                                         (+ (field ':objects-file-offset) (field ':conses-offset))
                                         (floor (field ':conses-bytes) 8))
            (world-cards world) (let ((cards (make-array (field ':cards-count))))
                                  (dotimes (i (length cards) cards)
                                    (setf (svref cards i)
                                          (loop :for j :below 4
                                                :sum (ash (aref bytes (+ (field ':cards-file-offset)
                                                                         (* 4 i) j))
                                                          (* 8 j))))))))
    world))

(defun world-root (world name)
  "Return the word of the root NAME of WORLD."
  (svref (world-header world) (+ (genesis:image-header-index ':roots) (genesis:root name))))

(defun %object-index (world address)
  "Return the word index in the object segment of ADDRESS, or NIL."
  (let ((offset (- address (world-base world))))
    (and (<= 0 offset) (< offset (* 8 (length (world-objects world)))) (zerop (mod offset 8))
         (floor offset 8))))

(defun %header-field (header field)
  (case field
    ((:widetag) (ldb (byte 8 0) header))
    ((:flags) (ldb (byte 8 (genesis:layout-constant ':header-flags-shift)) header))
    (otherwise (ldb (byte (genesis:layout-constant ':header-info-bits)
                          (genesis:layout-constant ':header-info-shift))
                    header))))

(defun world-object-name (world word)
  "Return the widetag name of the headered object WORD points to, or NIL."
  (let ((index (and (member (logand word 7) '(3 7)) (%object-index world (logandc2 word 7)))))
    (and index (gethash index (world-starts world))
         (%widetag-name (%header-field (svref (world-objects world) index) ':widetag)))))

(defun %slot (world word slot-number)
  (svref (world-objects world) (+ (%object-index world (logandc2 word 7)) slot-number)))

(defun %string-octets (world word)
  "Return the UTF-8 bytes of the string WORD points to, without the zero byte."
  (let* ((index (%object-index world (logandc2 word 7)))
         (header (svref (world-objects world) index))
         (ascii (logbitp (genesis:layout-constant ':flag-ascii) (%header-field header ':flags)))
         (count (cond (ascii (%header-field header ':info))
                      (t (ash (svref (world-objects world) (1+ index)) -2))))
         (start (* 8 (+ index (cond (ascii 1) (t 3)))))
         (octets (make-array count :element-type '(unsigned-byte 8))))
    (dotimes (i count octets)
      (let ((byte-address (+ start i)))
        (setf (aref octets i)
              (ldb (byte 8 (* 8 (mod byte-address 8)))
                   (svref (world-objects world) (floor byte-address 8))))))))

(defun world-string (world word)
  "Return the string WORD points to."
  (load:utf-8-decode (%string-octets world word)))

(defun world-symbol-name (world word)
  "Return the name of the symbol WORD points to."
  (world-string world (%slot world word (target:slot-index ':symbol ':name))))

;;;; Validation

(defun %fail (control &rest arguments)
  (error "Invalid world: ~?" control arguments))

(defun %object-size (world index name header)
  "Return the size in words of the object of type NAME at word INDEX."
  (let* ((info (%header-field header ':info))
         (layout (%object-layout name))
         (fixed (1+ (length (getf layout ':slots))))
         (tail (getf layout ':tail)))
    (case name
      ((:string)
       (when (logbitp (genesis:layout-constant ':flag-indirect) (%header-field header ':flags))
         (%fail "indirect string at word ~D" index))
       (cond ((logbitp (genesis:layout-constant ':flag-ascii) (%header-field header ':flags))
              (+ 1 (ceiling (1+ info) 8)))
             (t (+ 3 (ceiling (1+ (ash (svref (world-objects world) (1+ index)) -2)) 8)))))
      ((:template)
       (+ fixed info (ceiling (ash (svref (world-objects world) (+ index 3)) -2) 8)))
      (otherwise
       (+ fixed (cond ((null tail) 0)
                      ((eq (first tail) ':raw) (ceiling (* info (second tail)) 64))
                      (t info)))))))

(defun %scan-objects (world)
  "Record the start of every object of WORLD and check that they tile the segment."
  (let ((objects (world-objects world))
        (index 0))
    (loop :while (< index (length objects))
          :do (let* ((header (svref objects index))
                     (name (%widetag-name (%header-field header ':widetag))))
                (unless name
                  (%fail "bad widetag in header ~X at word ~D" header index))
                (setf (gethash index (world-starts world)) t)
                (incf index (%object-size world index name header))))
    (unless (= index (length objects))
      (%fail "the last object overruns the object segment"))))

(defun %check-word (world word where)
  "Check that WORD, found at WHERE, is a valid tagged value."
  (flet ((bad (why) (%fail "~A: word ~X ~A" where word why)))
    (case (logand word 7)
      ((0 2 4 6) nil)
      ((1) (let ((offset (- (logandc2 word 7) (world-conses-address world))))
             (unless (and (<= 0 offset) (< offset (* 8 (length (world-conses world))))
                          (zerop (mod offset 16)))
               (bad "is not a cons in the world"))))
      ((3 7) (let ((name (world-object-name world word)))
               (cond ((null name) (bad "is not an object in the world"))
                     ((eq (= (logand word 7) 7)
                          (not (member name '(:template :closure :funcallable-instance))))
                      (bad "has the wrong pointer tag")))))
      (otherwise
       (let ((subtag (ldb (byte 8 0) word)))
         (cond ((= subtag (genesis:layout-constant ':character-subtag))
                (unless (< (ash word -32) (genesis:layout-constant ':char-code-limit))
                  (bad "is a bad character")))
               ((= subtag (genesis:layout-constant ':single-float-subtag))
                (unless (zerop (ldb (byte 24 8) word))
                  (bad "is a bad single-float")))
               ((member word (list (genesis:layout-constant ':unbound-marker)
                                   (genesis:layout-constant ':tombstone-marker))))
               (t (bad "is not an immediate"))))))))

(defun %check-slots (world index name header)
  "Check the tagged words of the object of type NAME at word INDEX."
  (let* ((objects (world-objects world))
         (layout (%object-layout name))
         (slots (getf layout ':slots))
         (tail (getf layout ':tail))
         (where (format nil "~(~A~) at word ~D" name index)))
    (loop :for (nil kind) :in slots
          :for i :from 1
          :when (member kind '(:tagged :weak))
            :do (%check-word world (svref objects (+ index i)) where))
    (case name
      ((:string)
       (unless (logbitp (genesis:layout-constant ':flag-ascii) (%header-field header ':flags))
         (%check-word world (svref objects (+ index 2)) where)))
      ((:template)
       (dotimes (i (%header-field header ':info))
         (%check-word world (svref objects (+ index 6 i)) where)))
      (otherwise
       (when (and tail (member (first tail) '(:tagged :weak)))
         (dotimes (i (%header-field header ':info))
           (%check-word world (svref objects (+ index 1 (length slots) i)) where)))))))

(defun %fixnum-value (word where)
  (unless (zerop (logand word 3))
    (%fail "~A: ~X is not a fixnum" where word))
  (ash word -2))

(defun %check-string (world word)
  (let* ((index (%object-index world (logandc2 word 7)))
         (header (svref (world-objects world) index))
         (octets (%string-octets world word))
         (ascii (logbitp (genesis:layout-constant ':flag-ascii) (%header-field header ':flags)))
         (string (load:utf-8-decode octets))
         (terminator (+ (* 8 (+ index (cond (ascii 1) (t 3)))) (length octets))))
    (unless (= (length string) (%header-field header ':info))
      (%fail "string at word ~D has the wrong length" index))
    (unless (eq ascii (every (lambda (octet) (< octet 128)) octets))
      (%fail "string at word ~D has the wrong ASCII flag" index))
    (unless (equalp (tape:utf-8-encode string) octets)
      (%fail "string at word ~D is not valid UTF-8" index))
    (unless (zerop (ldb (byte 8 (* 8 (mod terminator 8)))
                        (svref (world-objects world) (floor terminator 8))))
      (%fail "string at word ~D has no zero byte" index))))

(defun %check-symbol (world word)
  (let ((index (%object-index world (logandc2 word 7)))
        (name (%slot world word (target:slot-index ':symbol ':name)))
        (package (%slot world word (target:slot-index ':symbol ':package)))
        (function (%slot world word (target:slot-index ':symbol ':function))))
    (unless (eq (world-object-name world name) ':string)
      (%fail "symbol at word ~D has no name" index))
    (unless (= (%header-field (svref (world-objects world) index) ':info)
               (genesis:fnv-1a (world-string world name)))
      (%fail "symbol ~A has the wrong hash" (world-string world name)))
    (unless (or (= package (world-root world ':nil))
                (eq (world-object-name world package) ':structure-instance))
      (%fail "symbol ~A has a bad package" (world-string world name)))
    (unless (= (logand function 7) 7)
      (%fail "symbol ~A has a function slot that is not a function" (world-string world name)))))

(defun %bytecode (world index)
  (let* ((objects (world-objects world))
         (length (ash (svref objects (+ index 3)) -2))
         (start (* 8 (+ index 6 (%header-field (svref objects index) ':info))))
         (bytecode (make-array length :element-type '(unsigned-byte 8))))
    (dotimes (i length bytecode)
      (setf (aref bytecode i)
            (ldb (byte 8 (* 8 (mod (+ start i) 8))) (svref objects (floor (+ start i) 8)))))))

(defparameter *area-instructions*
  '(:call :call-global :tail-call :tail-call-global :apply :tail-apply :mv-call :tail-mv-call
    :call-w :call-global-w :tail-call-w :tail-call-global-w :apply-w :tail-apply-w :mv-call-w
    :tail-mv-call-w :values :values-w :mv-bind :mv-bind-w :make-closure :make-closure-w
    :call-prim :call-prim-w)
  "Instructions whose last two operands are a first register and a count.")

(defparameter *header-instructions*
  '(:call :call-global :apply :mv-call :call-w :call-global-w :apply-w :mv-call-w)
  "Calls that write the callee's frame header in the three registers below the
first. A tail call keeps the frame's own header.")

(defun %check-instruction (instruction where frame-size constants offsets)
  (destructuring-bind (offset name &rest operands) instruction
    (let ((kinds (target:opcode-operands name))
          (first-index (and (member name *area-instructions*) (- (length operands) 2))))
      (loop :for kind :in kinds
            :for operand :in operands
            :for index :from 0
            :do (case kind
                  ((:const :const16)
                   (unless (< operand constants)
                     (%fail "~A: constant ~D out of range at ~D" where operand offset)))
                  ((:reg :reg16)
                   (unless (or (eq name ':lda-closed-w) (eql index first-index)
                               (< operand frame-size))
                     (%fail "~A: register ~D out of range at ~D" where operand offset)))
                  ((:jump8 :jump32)
                   (unless (gethash operand offsets)
                     (%fail "~A: jump to ~D is not to an instruction" where operand)))))
      (when (member name *area-instructions*)
        (let ((first (car (last operands 2)))
              (count (car (last operands))))
          (unless (<= (+ first count) frame-size)
            (%fail "~A: outgoing area beyond the frame at ~D" where offset))
          (when (and (member name *header-instructions*) (< first 3))
            (%fail "~A: call with first register ~D at ~D" where first offset)))))))

(defun %check-debug-info (world word where)
  "Check WORD, a template's debug-info slot: NIL, or the fixnum offset of a debug
info record in the cold section."
  (unless (= word (world-root world ':nil))
    (let ((offset (%fixnum-value word where))
          (cold (world-cold world)))
      (unless (< -1 offset (length cold))
        (%fail "~A: debug info offset ~D is outside the cold section" where offset))
      (handler-case (load:decode-debug-info cold offset)
        (error (condition)
          (%fail "~A: bad debug info at ~D: ~A" where offset condition))))))

(defun %check-template (world word)
  (let* ((index (%object-index world (logandc2 word 7)))
         (where (format nil "template at word ~D" index))
         (objects (world-objects world))
         (frame-size (%fixnum-value (svref objects (+ index 2)) where))
         (instructions (handler-case (disassemble:decode (%bytecode world index))
                         (error (condition) (%fail "~A: ~A" where condition))))
         (offsets (make-hash-table)))
    (%fixnum-value (svref objects (+ index 3)) where)
    (%check-debug-info world (svref objects (+ index 4)) where)
    (unless (member (second (first instructions)) '(:entry :entry-exact))
      (%fail "~A does not start with ENTRY or ENTRY-EXACT" where))
    (dolist (instruction instructions)
      (setf (gethash (first instruction) offsets) t))
    (loop :for (instruction . tail) :on instructions
          :do (%check-instruction instruction where frame-size
                                  (%header-field (svref objects index) ':info) offsets)
              (when (eq (second instruction) ':switch)
                (let ((op (second (first tail)))
                      (count (fourth instruction)))
                  (unless (and (plusp count) (member op '(:jump :jump-w))
                               (nthcdr count tail)
                               (loop :for entry :in tail :repeat count
                                     :always (eq (second entry) op)))
                    (%fail "~A: invalid jump table at ~D" where (first instruction))))))))

(defun %check-cards (world)
  (let ((card-words (floor (genesis:layout-constant ':card-bytes) 8))
        (last 0))
    (dotimes (card (length (world-cards world)))
      (let ((start (* card card-words)))
        (loop :for index :from last :to start
              :when (gethash index (world-starts world))
                :do (setf last index))
        (unless (= (svref (world-cards world) card) (- start last))
          (%fail "object-start table entry ~D is ~D, not ~D"
                 card (svref (world-cards world) card) (- start last)))))))

(defun %check-header (world)
  (let ((alignment (genesis:layout-constant ':segment-alignment))
        (card-bytes (genesis:layout-constant ':card-bytes)))
    (flet ((field (name) (world-header-field world name)))
      (unless (= (field ':abi) (layout:abi-fingerprint))
        (%fail "ABI fingerprint ~X is not src/vm/abi.h's" (field ':abi)))
      (dolist (name '(:preferred-base :objects-file-offset))
        (unless (zerop (mod (field name) alignment))
          (%fail "~(~A~) is not a multiple of ~D" name alignment)))
      (unless (= (field ':conses-offset) (* (field ':cards-count) card-bytes))
        (%fail "the cons segment does not start on the first card after the objects"))
      (unless (= (field ':cards-count) (ceiling (field ':objects-bytes) card-bytes))
        (%fail "wrong number of object-start table entries"))
      (unless (= (field ':root-count) (genesis:root-count))
        (%fail "wrong number of roots")))))

(defun %check-roots (world)
  (flet ((root (name) (world-root world name)))
    (dolist (name '(:nil :t))
      (unless (and (eq (world-object-name world (root name)) ':symbol)
                   (string= (world-symbol-name world (root name)) (symbol-name name)))
        (%fail "root ~(~A~) is not the symbol ~A" name name)))
    (unless (eq (world-object-name world (root ':initial-function)) ':template)
      (%fail "the initial function is not a template"))
    (unless (or (= (root ':trap-vector) (root ':nil))
                (eq (world-object-name world (root ':trap-vector)) ':simple-vector))
      (%fail "the trap vector is not NIL or a simple vector"))
    (unless (eq (world-object-name world (root ':undefined-function)) ':template)
      (%fail "the undefined function is not a template"))
    (unless (eq (world-object-name world (root ':lisp-roots)) ':simple-vector)
      (%fail "the Lisp roots are not a simple vector"))))

(defun validate-world (world)
  "Check WORLD against src/layout.lisp, signaling an error at the first problem.
Return a plist of the number of objects of each type and of conses."
  (let ((counts '()))
    (%check-header world)
    (%scan-objects world)
    (%check-cards world)
    (%check-roots world)
    (dolist (name (%root-names))
      (%check-word world (world-root world name) (format nil "root ~(~A~)" name)))
    (loop :for index :from 0 :below (length (world-objects world))
          :when (gethash index (world-starts world))
            :do (let* ((header (svref (world-objects world) index))
                       (name (%widetag-name (%header-field header ':widetag)))
                       (word (logior (+ (world-base world) (* 8 index))
                                     (cond ((member name '(:template :closure :funcallable-instance)) 7)
                                           (t 3)))))
                  (%check-slots world index name header)
                  (case name
                    ((:string) (%check-string world word))
                    ((:symbol) (%check-symbol world word))
                    ((:template) (%check-template world word)))
                  (incf (getf counts name 0))))
    (loop :for word :across (world-conses world)
          :for index :from 0
          :do (%check-word world word (format nil "cons word ~D" index)))
    (list* ':conses (floor (length (world-conses world)) 2) counts)))
