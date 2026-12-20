(defpackage #:miser-deflate
  (:use #:cl)
  (:export #:deflate #:inflate #:deflate-error #:output-limit-exceeded)
  (:documentation
   "DEFLATE compression (RFC 1951), with optional zlib (RFC 1950) or gzip
(RFC 1952) framing. All input and output is in octets."))

(in-package #:miser-deflate)

(define-condition deflate-error (simple-error) ()
  (:documentation "INFLATE could not decode the input."))

(define-condition output-limit-exceeded (deflate-error) ()
  (:documentation "The output would exceed MAX-OUTPUT-SIZE or the destination length."))

(defun %invalid (reason)
  (error 'deflate-error :format-control reason))

(defun %octets (size)
  (make-array size :element-type '(unsigned-byte 8)))

(defconstant +window+ 32768)
(defconstant +block-size+ 65535) ; Allow a stored block if compression loses.

;;;; Buffered I/O

(defstruct (input (:constructor %make-input (data end stream)) (:copier nil))
  data (at 0) end stream)

(defun %storage (array)
  (loop :for parent := (array-displacement array)
        :while parent :do (setq array parent)
        :finally (return array)))

(defun %input (source destination)
  (etypecase source
    (vector
     (unless (typep source '(vector (unsigned-byte 8)))
       (loop :for byte :across source :unless (typep byte '(unsigned-byte 8))
             :do (error 'type-error :datum byte :expected-type '(unsigned-byte 8))))
     ;; Preserve unread input even if one vector is displaced to the other.
     (when (and (vectorp destination) (eq (%storage source) (%storage destination)))
       (setq source (copy-seq source)))
     (%make-input source (length source) nil))
    ((and stream (satisfies input-stream-p))
     ;; One block, its match history, and two bytes for three-byte hashes.
     (%make-input (%octets (+ +window+ +block-size+ 2)) 0 source))))

(defun %ensure-input (input count &optional (keep 0))
  "Make COUNT bytes contiguous at AT, retaining KEEP bytes before AT.
Return NIL at EOF if fewer than COUNT bytes remain."
  (let ((data (input-data input)) (stream (input-stream input))
        (at (input-at input)) (end (input-end input)))
    (when (and stream (< (- end at) count))
      (let ((discard (- at keep)))
        (when (plusp discard)
          (replace data data :start2 discard :end2 end)
          (decf end discard)
          (setq at keep)))
      (loop :while (< (- end at) count) :do
        (let ((next (read-sequence data stream :start end)))
          (when (= next end)
            (setf (input-stream input) nil)
            (return))
          (setq end next)))
      (setf (input-at input) at (input-end input) end))
    (>= (- end at) count)))

(defun %output-limit (destination)
  (etypecase destination
    (null (1- array-dimension-limit))
    ((vector (unsigned-byte 8)) (length destination))
    ((and stream (satisfies output-stream-p)) most-positive-fixnum)))

(defun %check-size (needed limit)
  (when (> needed limit)
    (error 'output-limit-exceeded :format-control "Output exceeds ~D octets."
                                  :format-arguments (list limit))))

(defun %grow (output needed limit)
  (%check-size needed limit)
  (replace (%octets (min limit (max needed (* 2 (length output))))) output))

(defun %result (destination output count)
  (cond (destination (values destination count))
        ((= count (length output)) output)
        (t (subseq output 0 count))))

;;;; Framing

(defun %get (input size &optional big-endian)
  (unless (%ensure-input input size)
    (%invalid "Truncated input."))
  (let ((bytes (input-data input)) (at (input-at input)) (value 0))
    (incf (input-at input) size)
    (dotimes (i size value)
      (let ((index (if big-endian i (- size i 1))))
        (setq value (+ (ash value 8) (aref bytes (+ at index))))))))

(defun %put (bytes at size value &optional big-endian)
  (dotimes (i size)
    (let ((index (if big-endian (- size i 1) i)))
      (setf (aref bytes (+ at index)) (logand value 255))
      (setq value (ash value -8)))))

(defun %adler32 (bytes start end sum)
  (let ((a (logand sum #xffff)) (b (ash sum -16)) (i start))
    (loop :while (< i end) :do
      (let ((stop (min end (+ i 65536))))
        (loop :while (< i stop) :do
          (incf a (aref bytes i))
          (incf b a)
          (incf i)))
      (setq a (rem a 65521) b (rem b 65521)))
    (+ (ash b 16) a)))

(defparameter *crc-table*
  (let ((table (make-array 256)))
    (dotimes (i 256 table)
      (let ((crc i))
        (dotimes (j 8)
          (setq crc (logxor (ash crc -1) (if (oddp crc) #xedb88320 0))))
        (setf (svref table i) crc)))))

(declaim (inline %crc-byte))
(defun %crc-byte (table crc byte)
  (logxor (ash crc -8) (svref table (logand 255 (logxor crc byte)))))

(defun %crc32 (bytes start end sum)
  (let ((table *crc-table*) (crc (logxor #xffffffff sum)))
    (loop :for i :from start :below end :do
      (setq crc (%crc-byte table crc (aref bytes i))))
    (logxor #xffffffff crc)))

(defun %checksum (format sum bytes start end)
  (ecase format
    ((:raw) nil)
    ((:zlib) (%adler32 bytes start end (or sum 1)))
    ((:gzip) (%crc32 bytes start end (or sum 0)))))

(defun %zlib-window (input)
  (let* ((header (%get input 2 t))
         (size (ash header -12)))
    (unless (and (= (logand header #xf00) #x800) (<= size 7) (zerop (rem header 31)))
      (%invalid "Invalid zlib header."))
    (when (logbitp 5 header)
      (%invalid "Preset zlib dictionaries are not supported."))
    (ash 256 size)))

(defun %gzip-header (input)
  ;; The file name and comment have no size limit.
  (let ((crc #xffffffff))
    (flet ((octet ()
             (let ((byte (%get input 1)))
               (setq crc (%crc-byte *crc-table* crc byte))
               byte)))
      (unless (and (= (octet) 31) (= (octet) 139) (= (octet) 8))
        (%invalid "Invalid gzip header."))
      (let ((flags (octet)))
        (unless (zerop (logand flags #xe0))
          (%invalid "Reserved gzip flags."))
        (dotimes (i 6) (octet))
        (when (logbitp 2 flags)
          (dotimes (i (+ (octet) (ash (octet) 8))) (octet)))
        (dolist (bit '(3 4))
          (when (logbitp bit flags)
            (loop :until (zerop (octet)))))
        (when (logbitp 1 flags)
          (unless (= (%get input 2) (logand #xffff (logxor #xffffffff crc)))
            (%invalid "Incorrect gzip header CRC.")))))))

;;;; The two alphabets and their canonical Huffman codes

(defparameter *length-base*
  #(3 4 5 6 7 8 9 10 11 13 15 17 19 23 27 31 35 43 51 59 67 83 99 115 131 163 195 227 258))
(defparameter *length-extra*
  #(0 0 0 0 0 0 0 0 1 1 1 1 2 2 2 2 3 3 3 3 4 4 4 4 5 5 5 5 0))
(defparameter *distance-base*
  #(1 2 3 4 5 7 9 13 17 25 33 49 65 97 129 193 257 385 513 769 1025 1537
    2049 3073 4097 6145 8193 12289 16385 24577))
(defparameter *distance-extra*
  #(0 0 0 0 1 1 2 2 3 3 4 4 5 5 6 6 7 7 8 8 9 9 10 10 11 11 12 12 13 13))
(defparameter *code-order* #(16 17 18 0 8 7 9 6 10 5 11 4 12 3 13 2 14 1 15))

;; The low four bits of an entry give its width. The high bits hold
;; the wire bits when encoding, the symbol when decoding.
(defun %codes (widths &optional alphabet)
  (let* ((n (length widths))
         (codes (make-array n :initial-element 0))
         (next (make-array 16 :initial-element 0))
         (code 0)
         (longest 0))
    (dotimes (i n)
      (let ((width (svref widths i)))
        (incf (svref next width))
        (when (> width longest) (setq longest width))))
    (loop :for width :from 1 :to 15 :for count := (svref next width) :do
      (setf (svref next width) (ash code 1))
      (setq code (+ (svref next width) count))
      (when (> code (ash 1 width))
        (%invalid "Oversubscribed Huffman tree.")))
    (unless (or (= code #x8000)
                (and (= longest 1) (not (eq alphabet ':code-length)))
                (and (zerop longest) (eq alphabet ':distance)))
      (%invalid "Incomplete Huffman tree."))
    (dotimes (i n codes)
      (let ((width (svref widths i)))
        (when (plusp width)
          ;; Huffman codes, unlike other fields, go out high bit first.
          (let ((bits (svref next width)) (reversed 0))
            (incf (svref next width))
            (dotimes (j width)
              (setq reversed (+ (ash reversed 1) (logand bits 1))
                    bits (ash bits -1)))
            (setf (svref codes i) (+ (ash reversed 4) width))))))))

(defparameter *fixed-literals*
  (let ((widths (make-array 288 :initial-element 8)))
    (fill widths 9 :start 144 :end 256)
    (fill widths 7 :start 256 :end 280)
    (%codes widths)))

(defparameter *fixed-distances* (%codes (make-array 32 :initial-element 5)))

;;;; INFLATE

(defun %decode-table (codes)
  "Index by the next nine bits, and only for longer codes by six more."
  (let ((table (make-array 512 :initial-element nil)))
    (dotimes (i (length codes) table)
      (let* ((code (svref codes i))
             (width (logand code 15))
             (bits (ash code -4))
             (entry (+ (ash i 4) width)))
        (cond ((> width 9)
               (let* ((index (logand bits 511))
                      (sub (or (svref table index)
                               (setf (svref table index) (make-array 64 :initial-element nil)))))
                 (loop :for k :from (ash bits -9) :below 64 :by (ash 1 (- width 9))
                       :do (setf (svref sub k) entry))))
              ((plusp width)
               (loop :for k :from bits :below 512 :by (ash 1 width)
                     :do (setf (svref table k) entry))))))))

(defparameter *literal-table* (%decode-table *fixed-literals*))
(defparameter *distance-table* (%decode-table *fixed-distances*))

(declaim (inline %copy-match))
(defun %copy-match (output at n back)
  (let ((from (- at back)) (stop (+ at n)))
    ;; REPLACE pays off on long matches, but unlike DEFLATE it can't
    ;; copy bytes it has just produced.
    (cond ((and (>= n 48) (>= back n))
           (replace output output :start1 at :end1 stop :start2 from))
          ((and (>= n 24) (= back 1))
           (fill output (aref output from) :start at :end stop))
          (t
           (loop :while (< at stop) :do
             (setf (aref output at) (aref output (- at back)))
             (incf at))))
    stop))

(defun %inflate-blocks (source format output stream start limit window)
  (let* ((input (input-data source)) (index (input-at source)) (end (input-end source))
         (bits 0) (available 0)
         ;; BASE is the global offset of OUTPUT[0]. Only the bytes from
         ;; PENDING to AT still need to be checksummed and written.
         (base (if stream start 0)) (at (- start base)) (pending at)
         (capacity (min (- limit base) (length output))) (sum nil))
    (labels ((refill ()
               ;; ALIGN can give whole lookahead bytes back to the reader.
               (when (and (< (- end index) 6) (input-stream source))
                 (setf (input-at source) index)
                 (%ensure-input source 6 (ash available -3))
                 (setq index (input-at source) end (input-end source)))
               ;; Amortize refills over several codes, keeping BITS a fixnum.
               (loop :while (and (< available 48) (< index end)) :do
                 (setq bits (logior bits (ash (aref input index) available)))
                 (incf available 8)
                 (incf index)))
             (drop-bits (n)
               (when (< available n)
                 (%invalid "Truncated DEFLATE block."))
               (decf available n)
               (setq bits (ash bits (- 0 n))))
             (take (n)
               (when (< available n) (refill))
               (prog1 (logand bits (1- (ash 1 n))) (drop-bits n)))
             (decode (table)
               ;; Missing lookahead bits are zero. Only the bits actually
               ;; consumed must be present, even at the very end of input.
               (when (< available 15) (refill))
               (let ((entry (svref table (logand bits 511))))
                 (when (simple-vector-p entry)
                   (setq entry (svref entry (ldb (byte 6 9) bits))))
                 (unless entry (%invalid "Invalid Huffman code."))
                 (drop-bits (logand entry 15))
                 (ash entry -4)))
             (align ()
               (setf (input-at source) (- index (ash available -3)))
               (setq available 0 bits 0))
             (flush ()
               (setq sum (%checksum format sum output pending at))
               (when (and stream (< pending at))
                 (write-sequence output stream :start pending :end at)))
             (reserve (n)
               (when (> (+ at n) capacity)
                 (cond (stream
                        (%check-size (+ base at n) limit)
                        (flush)
                        ;; The buffer fits the history plus any stored block.
                        (let ((discard (- at +window+)))
                          (replace output output :start2 discard :end2 at)
                          (incf base discard)
                          (setq pending +window+ at +window+)))
                       (t (setq output (%grow output (+ at n) limit))))
                 (setq capacity (min (- limit base) (length output)))))
             (read-match (code distances)
               (when (> code 285) (%invalid "Reserved length code."))
               (let* ((l (- code 257))
                      (n (+ (svref *length-base* l) (take (svref *length-extra* l))))
                      (d (decode distances)))
                 (when (> d 29) (%invalid "Reserved distance code."))
                 (let ((back (+ (svref *distance-base* d) (take (svref *distance-extra* d)))))
                   (when (or (> back window) (> back (- (+ base at) start)))
                     (%invalid "Distance exceeds the available history."))
                   (reserve n)
                   (setq at (%copy-match output at n back)))))
             (read-tables ()
               (let* ((nl (+ 257 (take 5)))
                      (nd (+ 1 (take 5)))
                      (nc (+ 4 (take 4)))
                      (sizes (make-array 19 :initial-element 0))
                      (total (+ nl nd))
                      (widths (make-array total)))
                 (when (> nl 286)
                   (%invalid "Too many literal/length codes."))
                 (dotimes (i nc)
                   (setf (svref sizes (svref *code-order* i)) (take 3)))
                 ;; A repeat can cross the boundary between alphabets.
                 (let ((table (%decode-table (%codes sizes ':code-length))) (i 0))
                   (loop :for code := (decode table) :do
                     (cond ((< code 16)
                            (setf (svref widths i) code)
                            (incf i))
                           (t
                            (when (and (= code 16) (zerop i))
                              (%invalid "No code length to repeat."))
                            (let* ((n (case code
                                        ((16) (+ 3 (take 2)))
                                        ((17) (+ 3 (take 3)))
                                        ((18) (+ 11 (take 7)))))
                                   (width (if (= code 16) (svref widths (1- i)) 0)))
                              (when (> (+ i n) total)
                                (%invalid "Too many repeated code lengths."))
                              (fill widths width :start i :end (+ i n))
                              (incf i n))))
                         :until (= i total)))
                 (when (zerop (svref widths 256))
                   (%invalid "Missing end-of-block code."))
                 (values (%decode-table (%codes (subseq widths 0 nl)))
                         (%decode-table (%codes (subseq widths nl) ':distance))))))
      (declare (inline refill drop-bits take decode align flush reserve read-match read-tables))
      (loop :for header := (take 3) :for type := (ash header -1) :do
        (case type
          ((0)
           (align)
           (let ((n (%get source 2)))
             (unless (= (logxor n #xffff) (%get source 2))
               (%invalid "Incorrect stored block length."))
             (unless (%ensure-input source n)
               (%invalid "Truncated stored block."))
             (setq index (input-at source) end (input-end source))
             (reserve n)
             (replace output input :start1 at :start2 index :end2 (+ index n))
             (incf at n)
             (incf index n)))
          ((1 2)
           (multiple-value-bind (literals distances)
               (if (= type 1)
                   (values *literal-table* *distance-table*)
                   (read-tables))
             (loop :for code := (decode literals) :do
               (cond ((< code 256)
                      (reserve 1)
                      (setf (aref output at) code)
                      (incf at))
                     ((= code 256) (return))
                     (t (read-match code distances))))))
          (otherwise (%invalid "Reserved DEFLATE block type.")))
        (when (oddp header) (return)))
      (align)
      (flush)
      (values output (+ base at) sum))))

(defun inflate (source &key (format ':raw) destination max-output-size)
  "Decompress an octet vector or a binary input stream, reading to EOF.
FORMAT is :RAW, :ZLIB or :GZIP. Return a fresh simple octet vector by default.
With a binary output stream or (VECTOR (UNSIGNED-BYTE 8)) as DESTINATION,
return DESTINATION and the number of octets written. Write vectors from
index zero without resizing or changing the fill pointer. Leave streams
open. On error the destination may contain partial or unverified data.
Check wrapper checksums and concatenate the members of a gzip file.
Signal DEFLATE-ERROR for malformed or truncated input, trailing bytes, or
zlib streams requiring a preset dictionary. Signal its subtype
OUTPUT-LIMIT-EXCEEDED if the output would exceed the destination vector's
length or a non-NIL MAX-OUTPUT-SIZE."
  (check-type format (member :raw :zlib :gzip))
  (check-type max-output-size (or null (integer 0 *)))
  (let* ((capacity (%output-limit destination))
         (limit (if max-output-size (min capacity max-output-size) capacity))
         (input (%input source destination))
         (stream (and (streamp destination) destination))
         (output (cond (stream (%octets (min limit (+ +window+ +block-size+))))
                       (destination destination)
                       (t (%octets (min limit 65536 (max 256 (* 3 (length (input-data input)))))))))
         (at 0) (sum nil))
    (loop :for start := at :do
      (let ((window +window+))
        (case format
          ((:zlib) (setq window (%zlib-window input)))
          ((:gzip) (%gzip-header input)))
        (multiple-value-setq (output at sum)
          (%inflate-blocks input format output stream start limit window)))
      (case format
        ((:zlib)
         (unless (= (%get input 4 t) sum)
           (%invalid "Incorrect zlib checksum.")))
        ((:gzip)
         (unless (= (%get input 4) sum)
           (%invalid "Incorrect gzip CRC."))
         (unless (= (%get input 4) (logand #xffffffff (- at start)))
           (%invalid "Incorrect gzip member size."))))
      (unless (%ensure-input input 1) (return))
      (unless (eq format ':gzip)
        (%invalid "Trailing bytes after compressed data.")))
    (%result destination output at)))

;;;; DEFLATE: LZ77 parsing

(defun %indices (bases maximum)
  (let* ((end (1+ maximum)) (indices (%octets end)))
    (loop :for i :downfrom (1- (length bases)) :to 0 :do
      (fill indices i :start (svref bases i) :end end)
      (setq end (svref bases i)))
    indices))

(defparameter *length-index* (%indices *length-base* 258))
(defparameter *distance-index* (%indices *distance-base* +window+))

(defun %match (input at end candidate links base best)
  "Find a match longer than BEST. Bound the work even on long hash chains."
  (let* ((first (if (< at +window+) 0 (- at +window+)))
         (remaining (- end at))
         (limit (if (< remaining 258) remaining 258))
         (distance 0))
    (when (< best limit)
      (let ((head (aref input at)) (tail (aref input (+ at best))))
        (loop :repeat 32 :while (>= candidate first) :do
          (when (and (= (aref input (+ candidate best)) tail)
                     (= (aref input candidate) head))
            (let ((n 1))
              (loop :while (and (< n limit)
                                (= (aref input (+ candidate n)) (aref input (+ at n))))
                    :do (incf n))
              (when (> n best)
                (setq best n distance (- at candidate))
                (when (or (= best limit) (>= best 128)) (return))
                (setq tail (aref input (+ at best))))))
          ;; AT may already occupy the same ring slot as FIRST.
          (when (= candidate first) (return))
          (setq candidate (- (svref links (logand (+ base candidate) #x7fff)) base)))))
    (if (or (zerop distance) (and (= best 3) (> distance 4096)))
        (values 0 0)
        (values best distance))))

(defun %tokenize (source end base heads links tokens)
  "Record one fixnum per literal or match. The low nine bits of a match
hold its length and the rest its nonzero distance. HEADS and LINKS hold
absolute positions so sliding the input buffer only changes BASE."
  (let ((input (input-data source))
        (mask (1- (length heads)))
        (last (- (input-end source) 2))
        (literals (make-array 286 :initial-element 0))
        (distances (make-array 30 :initial-element 0))
        (count 0) (extra 0) (i (input-at source)))
    (labels ((hash (p)
               (let ((key (+ (ash (aref input p) 16) (ash (aref input (1+ p)) 8)
                             (aref input (+ p 2)))))
                 (logand mask (ash (* key #x9e3779b1) -16))))
             (insert (p)
               (cond ((< p last)
                      (let* ((key (hash p)) (prev (svref heads key)) (pos (+ base p)))
                        (setf (svref links (logand pos #x7fff)) prev
                              (svref heads key) pos)
                        (- prev base)))
                     (t -1)))
             (literal ()
               (let ((byte (aref input i)))
                 (incf (svref literals byte))
                 (setf (svref tokens count) byte)
                 (incf count)
                 (incf i))))
      (declare (inline hash insert literal))
      (loop :while (< i end) :do
        (let ((prev (insert i)))
          (multiple-value-bind (n distance)
              (if (minusp prev) (values 0 0) (%match input i end prev links base 2))
            (cond ((zerop n) (literal))
                  (t
                   ;; Prefer a literal followed by a longer match.
                   (let ((next (1+ i)))
                     (when (and (< n 32) (< (+ next n) end))
                       (multiple-value-bind (better back)
                           (%match input next end (- (svref heads (hash next)) base) links base n)
                         (when (plusp better)
                           (literal)
                           (setq n better distance back))))
                     (loop :for p :from next :below (+ i n) :do (insert p)))
                   (let ((l (aref *length-index* n)) (d (aref *distance-index* distance)))
                     (incf (svref literals (+ 257 l)))
                     (incf (svref distances d))
                     (incf extra (+ (svref *length-extra* l) (svref *distance-extra* d))))
                   (setf (svref tokens count) (+ (ash distance 9) n))
                   (incf count)
                   (incf i n)))))))
    (setf (svref literals 256) 1)
    (values count literals distances extra)))

;;;; DEFLATE: choosing and describing the codes

(defun %widths (frequencies limit)
  (let* ((size (length frequencies))
         (widths (make-array size :initial-element 0))
         (leaves (loop :for i :below size :when (plusp (svref frequencies i)) :collect i))
         (n (length leaves))
         (tree (make-array (* 2 n))))
    (when (< n 2)
      (let ((leaf (or (first leaves) 0)))
        (setf (svref widths leaf) 1 (svref widths (if (zerop leaf) 1 0)) 1))
      (return-from %widths widths))
    (setq leaves (sort leaves #'< :key (lambda (i) (svref frequencies i))))
    ;; Merging the two lightest nodes produces parents in sorted order.
    ;; Keep two queues in TREE, reusing each weight for its parent index
    ;; and then its depth. If too deep, halve the weights, rounding up.
    (loop :for shift :downfrom 0 :do
      (loop :for i :from 0 :for symbol :in leaves :do
        (setf (svref tree i) (1+ (ash (1- (svref frequencies symbol)) shift))))
      (let ((leaf 0) (parent n) (next n))
        (flet ((lightest ()
                 (cond ((and (< leaf n)
                             (or (= parent next) (<= (svref tree leaf) (svref tree parent))))
                        (prog1 leaf (incf leaf)))
                       (t (prog1 parent (incf parent))))))
          (loop :repeat (1- n) :do
            (let* ((a (lightest)) (b (lightest)))
              (setf (svref tree next) (+ (svref tree a) (svref tree b))
                    (svref tree a) next
                    (svref tree b) next)
              (incf next))))
        (setf (svref tree (1- next)) 0)
        (loop :for i :downfrom (- next 2) :to 0 :do
          (setf (svref tree i) (1+ (svref tree (svref tree i))))))
      ;; The lightest leaf is at maximum depth.
      (when (<= (svref tree 0) limit)
        (loop :for i :from 0 :for symbol :in leaves :do
          (setf (svref widths symbol) (svref tree i)))
        (return widths)))))

(defun %runs (widths)
  "Run-length encode the dynamic block's code lengths (RFC 1951, 3.2.7)."
  (let ((frequencies (make-array 19 :initial-element 0))
        (runs '()) (i 0) (end (length widths)))
    (flet ((emit (code extra)
             (incf (svref frequencies code))
             (push (cons code extra) runs)))
      (loop :while (< i end) :do
        (let ((start i) (width (svref widths i)))
          (loop :while (and (< i end) (= (svref widths i) width)) :do (incf i))
          (unless (zerop width)
            (emit width 0)
            (incf start))
          (let ((n (- i start)))
            (loop :while (>= n 3) :do
              (let ((run (min n (if (zerop width) 138 6))))
                (cond ((plusp width) (emit 16 (- run 3)))
                      ((>= run 11) (emit 18 (- run 11)))
                      (t (emit 17 (- run 3))))
                (decf n run)))
            (dotimes (j n) (emit width 0))))))
    (values (nreverse runs) frequencies)))

(defun %header (literals distances)
  "Return the dynamic header as packed fields, and its exact bit cost."
  (let* ((nl (1+ (position-if #'plusp literals :from-end t)))
         (nd (1+ (position-if #'plusp distances :from-end t)))
         (widths (concatenate 'simple-vector (subseq literals 0 nl) (subseq distances 0 nd)))
         (fields '()) (cost 0))
    (flet ((field (value width)
             (push (+ (ash value 4) width) fields)
             (incf cost width)))
      (multiple-value-bind (runs frequencies) (%runs widths)
        (let* ((sizes (%widths frequencies 7))
               (codes (%codes sizes))
               (nc 19))
          (loop :while (and (> nc 4) (zerop (svref sizes (svref *code-order* (1- nc)))))
                :do (decf nc))
          (field (- nl 257) 5)
          (field (1- nd) 5)
          (field (- nc 4) 4)
          (dotimes (i nc) (field (svref sizes (svref *code-order* i)) 3))
          (dolist (run runs)
            (let* ((symbol (car run)) (code (svref codes symbol)))
              (push code fields)
              (incf cost (logand code 15))
              (case symbol
                ((16) (field (cdr run) 2))
                ((17) (field (cdr run) 3))
                ((18) (field (cdr run) 7))))))))
    (values (nreverse fields) cost)))

(defun %cost (frequencies codes)
  (loop :for i :below (length frequencies)
        :sum (* (svref frequencies i) (logand 15 (svref codes i)))))

(defun %block-codes (literals distances budget)
  "Choose fixed or dynamic codes, or NIL to store the block verbatim.
BUDGET is the cost of storing, less the block tag and match extra bits."
  (let ((fixed (+ (%cost literals *fixed-literals*) (%cost distances *fixed-distances*))))
    (when (> (min fixed budget) 128)
      (let* ((lw (%widths literals 15)) (dw (%widths distances 15))
             (lc (%codes lw)) (dc (%codes dw)))
        (multiple-value-bind (header bits) (%header lw dw)
          (when (< (+ bits (%cost literals lc) (%cost distances dc)) (min fixed budget))
            (return-from %block-codes (values lc dc header))))))
    (if (<= fixed budget)
        (values *fixed-literals* *fixed-distances* nil)
        (values nil nil nil))))

;;;; DEFLATE: writing blocks

(defun %deflate-blocks (source format destination limit)
  (%ensure-input source (+ +block-size+ 2))
  (let* ((input (input-data source))
         (initial (input-end source))
         (heads (make-array (ash 1 (min 16 (integer-length initial))) :initial-element -1))
         (links (make-array (min initial +window+)))
         (tokens (make-array (min initial +block-size+)))
         ;; A block never exceeds its stored size. Allow six bytes for
         ;; the block header and alignment and 18 for gzip framing.
         (output (%octets (+ (length tokens) 24)))
         (at (ecase format
               ((:raw) 0)
               ((:zlib) (%put output 0 2 #x789c t) 2)
               ((:gzip) (replace output #(31 139 8 0 0 0 0 0 0 255)) 10)))
         (target (or destination (%octets 0)))
         (total 0) (written 0) (sum nil)
         (bits 0) (held 0))
    (labels ((emit (value width)
               (setq bits (logior bits (ash value held)))
               (incf held width)
               (loop :while (>= held 8) :do
                 (setf (aref output at) (logand bits 255))
                 (incf at)
                 (setq bits (ash bits -8))
                 (decf held 8)))
             (field (entry)
               (emit (ash entry -4) (logand entry 15)))
             (write-token (token lc dc)
               (cond ((< token 256) (field (svref lc token)))
                     (t
                      (let* ((n (logand token 511)) (back (ash token -9))
                             (l (aref *length-index* n)) (d (aref *distance-index* back)))
                        (field (svref lc (+ l 257)))
                        (emit (- n (svref *length-base* l)) (svref *length-extra* l))
                        (field (svref dc d))
                        (emit (- back (svref *distance-base* d)) (svref *distance-extra* d))))))
             (align ()
               (when (plusp held) (emit 0 (- 8 held)))))
      (declare (inline emit field write-token align))
      (loop :for start := (input-at source)
            :for end := (input-end source)
            :for stop := (min end (+ start +block-size+))
            :for final := (if (= stop end) 1 0)
            :for size := (- stop start)
            :for padding := (logand (- 5 held) 7) :do
        (multiple-value-bind (count literals distances extra)
            (%tokenize source stop (- total start) heads links tokens)
          (multiple-value-bind (lc dc header)
              (%block-codes literals distances (- (+ padding 32 (* 8 size)) extra))
            (cond ((null lc)
                   (emit final 3)
                   (align)
                   (%put output at 2 size)
                   (%put output (+ at 2) 2 (logxor size #xffff))
                   (incf at 4)
                   (replace output input :start1 at :start2 start :end2 stop)
                   (incf at size))
                  (t
                   (emit (+ final (if header 4 2)) 3)
                   (dolist (entry header) (field entry))
                   (dotimes (i count) (write-token (svref tokens i) lc dc))
                   (field (svref lc 256))))))
        (incf total size)
        (setq sum (%checksum format sum input start stop))
        (when (= final 1)
          (align)
          (case format
            ((:zlib)
             (%put output at 4 sum t)
             (incf at 4))
            ((:gzip)
             (%put output at 4 sum)
             (%put output (+ at 4) 4 total)
             (incf at 8))))
        ;; Emit only whole bytes. BITS retains any partial byte until
        ;; the next block header or the final alignment.
        (cond ((streamp target) (write-sequence output target :end at))
              (t
               (when (> (+ written at) (length target))
                 (setq target (%grow target (+ written at) limit)))
               (replace target output :start1 written :end2 at)))
        (incf written at)
        (when (= final 1) (return (%result destination target written)))
        (setq at 0)
        (setf (input-at source) stop)
        (%ensure-input source (+ +block-size+ 2) +window+)))))

(defun deflate (source &key (format ':raw) destination)
  "Compress an octet vector or a binary input stream, reading to EOF.
FORMAT is :RAW, :ZLIB or :GZIP. Return a fresh simple octet vector by default.
With a binary output stream or (VECTOR (UNSIGNED-BYTE 8)) as DESTINATION,
return DESTINATION and the number of octets written. Write vectors from
index zero without resizing or changing the fill pointer. Signal
OUTPUT-LIMIT-EXCEEDED if the vector is too short. Leave streams open.
On error the destination may contain partial output."
  (check-type format (member :raw :zlib :gzip))
  (let ((limit (%output-limit destination)))
    (%deflate-blocks (%input source destination) format destination limit)))

#+miser (miser-ext:lock-package "MISER-DEFLATE")
(provide "miser-deflate")
(provide "MISER-DEFLATE")
