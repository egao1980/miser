;;;; Run as: build/miser tests/deflate.lisp

(defpackage #:miser-internal/tests/deflate
  (:use #:cl))

(in-package #:miser-internal/tests/deflate)

(assert (not (find-package "MISER-DEFLATE")))
(require "miser-deflate")
(assert (null (require ':miser-deflate)))
(assert (miser-ext:package-locked-p "MISER-DEFLATE"))

(defun invalid-p (bytes &optional (format ':raw))
  (handler-case (progn (miser-deflate:inflate bytes :format format) nil)
    (miser-deflate:deflate-error () t)))

;; A stored block followed by a fixed code copying five bytes from two
;; bytes back. The match crosses the block boundary and overlaps itself.
(assert (equalp #(97 98 97 98 97 98 97)
                (miser-deflate:inflate #(0 2 0 253 255 97 98 3 67 0))))

;; A literal-only dynamic block with an empty distance tree. Both the
;; literal and end marker need the full 15 bits of their codes.
(let ((block (concatenate 'vector #(5 224 1 144 36 73 146 36 73 34 177 168 121 100 245 236 61)
                                  (make-array 120 :initial-element 0) #(60 252 255 254 255))))
  (assert (equalp #(14) (miser-deflate:inflate block))))

;; Independent zlib encodings of "hello" and 1,000 copies of "XYZ".
(assert (equalp (miser-ext:string-to-octets "hello")
                (miser-deflate:inflate #(120 156 203 72 205 201 201 7 0 6 44 2 21) :format ':zlib)))
(let* ((dynamic #(237 194 65 17 0 0 12 2 160 154 106 255 32 171 177 7 28 233 162 170 170 254 126))
       (bytes (miser-deflate:inflate dynamic :max-output-size 3000)))
  (assert (= 3000 (length bytes)))
  (dotimes (i 3000)
    (assert (= (+ 88 (rem i 3)) (aref bytes i))))
  (assert (handler-case (progn (miser-deflate:inflate dynamic :max-output-size 2999) nil)
            (miser-deflate:output-limit-exceeded () t)))
  (let ((short (make-array 3000 :element-type '(unsigned-byte 8) :initial-element 0
                                :adjustable t :fill-pointer 2999)))
    (assert (handler-case (progn (miser-deflate:inflate dynamic :destination short) nil)
              (miser-deflate:output-limit-exceeded () t)))
    (assert (= 2999 (fill-pointer short)))
    (assert (zerop (aref short 2999)))))

;; A displaced destination can overlap the checksum that INFLATE still needs.
(let* ((source (miser-deflate:deflate #(1 2 3 4 5) :format ':zlib))
       (tail (make-array 5 :element-type '(unsigned-byte 8) :displaced-to source
                           :displaced-index-offset (- (length source) 5))))
  (multiple-value-bind (output count)
      (miser-deflate:inflate source :format ':zlib :destination tail)
    (assert (eq output tail))
    (assert (= 5 count))
    (assert (equalp #(1 2 3 4 5) output))))

;; The first member has an extra field, name, comment and header CRC.
(let* ((hello #(31 139 8 30 0 0 0 0 0 255 4 0 65 66 0 0 120 0 121 0 45 19
                203 72 205 201 201 7 0 134 166 16 54 5 0 0 0))
       (both (concatenate 'vector hello (miser-deflate:deflate #(33) :format ':gzip))))
  (assert (equalp (miser-ext:string-to-octets "hello!")
                  (miser-deflate:inflate both :format ':gzip :max-output-size 6)))
  (let ((buffer (make-array 7 :element-type '(unsigned-byte 8) :initial-element 255)))
    (assert (handler-case
                (progn
                  (miser-deflate:inflate both :format ':gzip :destination buffer :max-output-size 5)
                  nil)
              (miser-deflate:output-limit-exceeded () t)))
    (assert (= 255 (aref buffer 5)))
    (multiple-value-bind (output count)
        (miser-deflate:inflate both :format ':gzip :destination buffer)
      (assert (eq output buffer))
      (assert (= 6 count))
      (assert (equalp buffer #(104 101 108 108 111 33 255)))))
  (dolist (i '(20 29 33))
    (let ((bad (copy-seq hello)))
      (incf (aref bad i))
      (assert (invalid-p bad ':gzip)))))

(dolist (bad '(#(7)                   ; reserved block type
               #(1 1 0 0 0 65)        ; mismatched LEN and NLEN
               #(3)                   ; truncated end-of-block code
               #(3 2 0)               ; match before any output
               #(27 3)                ; reserved length code 286
               #(3 62)                ; reserved distance code 30
               #(5 0 0 0)             ; empty code-length tree
               #(3 0 0)))             ; trailing data
  (assert (invalid-p bad)))
;; Exercise reserved length/distance rejection inside %INFLATE-FAST (>= 9
;; input bytes, >= 261 output capacity), paired with valid control streams
;; that differ only in the 8-bit literal/length or 5-bit distance code.
(let ((tail #(16 0 239 255 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16))
      (dest (make-array 512 :element-type '(unsigned-byte 8))))
  (assert (= 17 (nth-value 1 (miser-deflate:inflate (concatenate 'vector #(98 0 4) tail)
                                                    :destination dest))))
  (assert (= 20 (nth-value 1 (miser-deflate:inflate (concatenate 'vector #(98 0 2 64 0) tail)
                                                    :destination dest))))
  (dolist (prefix '(#(26 3 4) #(98 0 62 64 0)))
    (assert (handler-case
                (progn (miser-deflate:inflate (concatenate 'vector prefix tail) :destination dest)
                       nil)
              (miser-deflate:deflate-error () t)))))
(assert (invalid-p #(120 156 3 0 0 0 0 2) ':zlib))
;; LZ4 blocks with matches must end with >= 5 literals and start the last
;; match >= 12 decompressed bytes before the block end.
(assert (equalp #(65 65 65 65 65 65 65 65 66 67 68 69 70)
                (miser-deflate:inflate
                 #(4 34 77 24 64 64 192 10 0 0 0 19 65 1 0 80 66 67 68 69 70 0 0 0 0)
                 :format ':lz4)))
(dolist (bad-lz4 '(#(4 34 77 24 64 64 192 4 0 0 0 16 65 1 0 0 0 0 0)
                   #(4 34 77 24 64 64 192 9 0 0 0 20 65 1 0 64 66 66 66 66 0 0 0 0)
                   #(4 34 77 24 64 64 192 10 0 0 0 16 65 1 0 80 66 67 68 69 70 0 0 0 0)))
  (assert (invalid-p bad-lz4 ':lz4)))

;; Independent LZ4 frame (with content size, block checksum and content
;; checksum) for 1,000 copies of "XYZ", preceded by a skippable frame.
(let* ((skippable #(85 42 77 24 3 0 0 0 1 2 3))
       (xyz #(4 34 77 24 124 64 184 11 0 0 0 0 0 0 15
              24 0 0 0 63 88 89 90 3 0 255 255 255 255 255 255 255 255 255 255 255 168 80 89 90 88 89 90
              71 143 155 58 0 0 0 0 211 184 21 8))
       (framed (concatenate 'vector skippable xyz))
       (bytes (miser-deflate:inflate framed :format ':lz4 :max-output-size 3000)))
  (assert (= 3000 (length bytes)))
  (dotimes (i 3000)
    (assert (= (+ 88 (rem i 3)) (aref bytes i))))
  ;; Isolate content-size validation by updating the header checksum too.
  (let ((bad-size (copy-seq xyz)))
    (incf (aref bad-size 6))
    (setf (aref bad-size 14) 147)
    (assert (invalid-p bad-size ':lz4)))
  (dolist (i '(14 43 51))
    (let ((bad (copy-seq xyz)))
      (incf (aref bad i))
      (assert (invalid-p bad ':lz4))))
  (let ((buffer (make-array 5 :element-type '(unsigned-byte 8) :initial-element 255)))
    (assert (handler-case
                (progn (miser-deflate:inflate xyz :format ':lz4 :destination buffer :max-output-size 4) nil)
              (miser-deflate:output-limit-exceeded () t)))
    (assert (= 255 (aref buffer 4)))))

;; Short reads and nonseekable streams. Check the output as it arrives,
;; including that the first write precedes the last read on large inputs.
(require "miser-gray")

(defclass chunked-input (miser-gray:fundamental-binary-input-stream)
  ((bytes :initarg :bytes) (chunk :initarg :chunk :initform 4093) (at :initform 0)))

(defmethod miser-gray:stream-read-sequence ((in chunked-input) buffer &optional (start 0) end)
  (with-slots (bytes chunk at) in
    (let ((n (min chunk (- (length bytes) at) (- (or end (length buffer)) start))))
      (replace buffer bytes :start1 start :start2 at :end2 (+ at n))
      (incf at n)
      (+ start n))))

(defclass checking-output (miser-gray:fundamental-binary-output-stream)
  ((bytes :initarg :bytes) (at :initform 0) (input :initarg :input :initform nil)))

(defmethod miser-gray:stream-write-sequence ((out checking-output) buffer &optional (start 0) end)
  (with-slots (bytes at input) out
    (let* ((end (or end (length buffer))) (stop (+ at (- end start))))
      (when (and input (zerop at))
        (assert (< 0 stop (length bytes)))
        (when (streamp input)
          (assert (< (slot-value input 'at) (length (slot-value input 'bytes))))))
      (assert (null (mismatch bytes buffer :start1 at :end1 stop :start2 start :end2 end)))
      (setq at stop)))
  buffer)

(defun check-streaming (function format in expected)
  (let ((out (make-instance 'checking-output :bytes expected :input in)))
    (multiple-value-bind (result count)
        (funcall function in :format format :destination out)
      (assert (eq result out))
      (assert (= count (length expected) (slot-value out 'at)))
      (assert (open-stream-p out))
      (when (streamp in)
        (assert (= (length (slot-value in 'bytes)) (slot-value in 'at)))
        (assert (open-stream-p in))))))

(dolist (format '(:raw :zlib :lz4))
  (let ((bytes (concatenate 'vector (miser-deflate:deflate #() :format format) #(0))))
    (assert (invalid-p (make-instance 'chunked-input :bytes bytes :chunk 1) format))))

;; Split headers and trailers across one-byte reads. The output limit
;; covers concatenated members/frames, even after several writes to the stream.
(dolist (format '(:gzip :lz4))
  (let* ((data (make-array 120000 :element-type '(unsigned-byte 8) :initial-element 42))
         (first (miser-deflate:deflate data :format format))
         (empty (miser-deflate:deflate #() :format format))
         (both (concatenate 'vector first empty first))
         (expected (concatenate 'vector data data))
         (limit (1- (length expected)))
         (in (make-instance 'chunked-input :bytes both :chunk 1))
         (out (make-instance 'checking-output :bytes expected)))
    (assert (equalp expected (miser-deflate:inflate in :format format)))
    (assert (handler-case
                (progn
                  (miser-deflate:inflate both :format format :destination out :max-output-size limit)
                  nil)
              (miser-deflate:output-limit-exceeded () t)))
    (assert (<= (length data) (slot-value out 'at) limit))))

;; A match at distance one may not use the previous member/frame's last byte.
(let* ((member (miser-deflate:deflate #(42 42 42) :format ':gzip))
       (bad (concatenate 'vector member (subseq member 0 10) #(3 2 0)
                         (subseq member (- (length member) 8))))
       (out (make-instance 'checking-output :bytes #(42 42 42 42 42 42))))
  (assert (handler-case (progn (miser-deflate:inflate bad :format ':gzip :destination out) nil)
            (miser-deflate:deflate-error () t)))
  (assert (= 3 (slot-value out 'at))))

(let* ((frame (miser-deflate:deflate #(42 42 42 42) :format ':lz4))
       ;; Valid 13-byte block (8-byte match at offset 1 + 5 literals = 13 >= 12):
       ;; legal as a linked block in the same frame, illegal at start of a new frame.
       (ref-chunk #(9 0 0 0 4 1 0 80 1 2 3 4 5))
       (good-linked (concatenate 'vector #(4 34 77 24 #x40 #x40 192 4 0 0 128 42 42 42 42)
                                 ref-chunk #(0 0 0 0)))
       (bad (concatenate 'vector frame (subseq frame 0 7) ref-chunk #(0 0 0 0)))
       (out (make-instance 'checking-output
                           :bytes #(42 42 42 42 42 42 42 42 42 42 42 42 1 2 3 4 5))))
  (assert (equalp #(42 42 42 42 42 42 42 42 42 42 42 42 1 2 3 4 5)
                  (miser-deflate:inflate good-linked :format ':lz4)))
  (assert (handler-case (progn (miser-deflate:inflate bad :format ':lz4 :destination out) nil)
            (miser-deflate:deflate-error () t)))
  (assert (= 4 (slot-value out 'at))))

;; Independent LZ4 blocks (FLG #x60, 256 KiB BD #x50, HC 251) still retain
;; 64 KiB of in-block match history when streaming across buffer flushes,
;; while forbidding back-references into an earlier block.
(let* ((expected (make-array 200009 :element-type '(unsigned-byte 8)))
       (block (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
  (dotimes (i (length expected))
    (setf (aref expected i) (rem i 251)))
  (flet ((emit (b) (vector-push-extend b block))
         (emit-run (extra)
           (loop :while (>= extra 255) :do (vector-push-extend 255 block) (decf extra 255))
           (vector-push-extend extra block)))
    ;; 80,000 literals + 4-byte match fit in 131,072; the next 60,000 literals
    ;; flush and slide the buffer; the 60,000-byte match at offset 62,750
    ;; (250 * 251 > 60,000) reaches back into the retained 64 KiB window.
    (emit #xf0)
    (emit-run (- 80000 15))
    (dotimes (i 80000) (emit (aref expected i)))
    (emit 251)
    (emit 0)
    (emit #xff)
    (emit-run (- 60000 15))
    (dotimes (i 60000) (emit (aref expected (+ 80004 i))))
    (emit (logand 62750 255))
    (emit (ash 62750 -8))
    (emit-run (- 60000 19))
    (emit (ash 5 4))
    (dotimes (i 5) (emit (aref expected (+ 200004 i)))))
  (let* ((n (length block))
         (hdr (vector 4 34 77 24 #x60 #x50 251
                      (logand n 255) (ldb (byte 8 8) n) (ldb (byte 8 16) n) 0))
         (good (concatenate 'vector hdr block #(0 0 0 0)))
         (bad-second (concatenate 'vector hdr block #(9 0 0 0 4 1 0 80 1 2 3 4 5 0 0 0 0)))
         (out (make-instance 'checking-output :bytes expected)))
    (multiple-value-bind (result count)
        (miser-deflate:inflate (make-instance 'chunked-input :bytes good)
                               :format ':lz4 :destination out)
      (assert (eq result out))
      (assert (= count (length expected) (slot-value out 'at))))
    (assert (invalid-p bad-second ':lz4))))

;; A match at the full window distance after several stored blocks, then
;; a long overlapping run. Both cross buffer boundaries.
(let* ((prefix (* 3 65535))
       (bytes (make-array (+ prefix 32768 65536) :element-type '(unsigned-byte 8)
                                                  :initial-element 42))
       (state 1))
  (dotimes (i prefix)
    (setq state (rem (* 48271 state) 2147483647))
    (setf (aref bytes i) (logand state 255)))
  (replace bytes bytes :start1 prefix :start2 (- prefix 32768) :end2 prefix)
  ;; Read across input buffer boundaries and exercise both bulk match
  ;; paths in a destination with a nonzero displacement.
  (let* ((n (length bytes))
         (storage (make-array (+ n 2) :element-type '(unsigned-byte 8) :initial-element 255))
         (view (make-array n :element-type '(unsigned-byte 8) :displaced-to storage
                             :displaced-index-offset 1))
         (path (format nil "build/test-deflate-~D.gz" (miser-sys:getpid)))
         (stream (open path :direction ':io :element-type '(unsigned-byte 8)
                            :if-exists ':error :if-does-not-exist ':create)))
    (unwind-protect
         (progn
           (multiple-value-bind (out count)
               (miser-deflate:deflate bytes :format ':gzip :destination stream)
             (assert (eq out stream))
             (assert (= count (file-position stream))))
           (file-position stream 0)
           (assert (equalp bytes (miser-deflate:inflate stream :format ':gzip :destination view)))
           (assert (= 255 (aref storage 0) (aref storage (1+ n))))
           (assert (open-stream-p stream))
           (assert (null (read-byte stream nil))))
      (close stream)
      (delete-file path)))
  (dolist (format '(:raw :zlib :gzip :lz4))
    (let ((encoded (miser-deflate:deflate bytes :format format))
          (shared (copy-seq bytes)))
      (assert (< (length encoded) (+ prefix 4096)))
      (assert (equalp bytes (miser-deflate:inflate encoded :format format)))
      ;; Displaced input views must neither copy the backing storage nor
      ;; match bytes before the displaced offset.
      (let* ((padded (concatenate '(vector (unsigned-byte 8))
                                  (make-array 512 :element-type '(unsigned-byte 8)
                                                  :initial-element 99)
                                  bytes))
             (in-view (make-array (length bytes) :element-type '(unsigned-byte 8)
                                                 :displaced-to padded
                                                 :displaced-index-offset 512))
             (enc-padded (concatenate '(vector (unsigned-byte 8)) #(99 99 99) encoded))
             (enc-view (make-array (length encoded) :element-type '(unsigned-byte 8)
                                                    :displaced-to enc-padded
                                                    :displaced-index-offset 3)))
        (assert (equalp bytes
                        (miser-deflate:inflate
                         (miser-deflate:deflate in-view :format format) :format format)))
        (assert (equalp bytes (miser-deflate:inflate enc-view :format format))))
      (multiple-value-bind (out count)
          (miser-deflate:deflate shared :format format :destination shared)
        (assert (eq out shared))
        (assert (= count (length encoded)))
        (assert (null (mismatch out encoded :end1 count))))
      (let* ((size (length encoded))
             (buffer (make-array size :element-type '(unsigned-byte 8) :fill-pointer t
                                      :adjustable t)))
        (assert (equalp encoded (miser-deflate:deflate bytes :format format :destination buffer)))
        (decf (fill-pointer buffer))
        (assert (handler-case
                    (progn (miser-deflate:deflate bytes :format format :destination buffer) nil)
                  (miser-deflate:output-limit-exceeded () t)))
        (assert (= (1- size) (fill-pointer buffer))))
      (check-streaming #'miser-deflate:deflate format (make-instance 'chunked-input :bytes bytes)
                       encoded)
      (check-streaming #'miser-deflate:inflate format (make-instance 'chunked-input :bytes encoded)
                       bytes)
      (check-streaming #'miser-deflate:inflate format encoded bytes))
    (assert (equalp #() (miser-deflate:inflate (miser-deflate:deflate #() :format format)
                                               :format format :max-output-size 0)))))
