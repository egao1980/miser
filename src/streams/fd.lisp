(defpackage #:miser-internal/streams/fd
  (:use #:cl #:miser-internal/kernel/primitives #:miser-internal/streams/base #:miser-internal/streams/external-formats)
  (:import-from #:miser-internal/kernel/strings #:builder-add-bytes #:string-octets)
  (:import-from #:miser-internal/kernel/locks #:make-lock #:lock-owner #:try-grab-lock #:release-lock)
  (:export
   #:file-stream-p
   #:element-format
   #:make-fd-stream
   #:file-stream-fd
   #:fd-open-p
   #:fd-pathname
   #:fd-input-p
   #:fd-output-p
   #:fd-binary-p
   #:fd-element-type
   #:fd-external-format
   #:fd-interactive-p
   #:fd-read-char
   #:fd-read-characters
   #:fd-buffered-line
   #:fd-read-run
   #:fd-read-char-no-hang
   #:fd-unread-char
   #:fd-read-byte
   #:fd-read-bytes
   #:fd-listen
   #:fd-listen-status
   #:fd-input-buffered-p
   #:fd-output-buffered-p
   #:fd-close-action-p
   #:fd-clear-input
   #:fd-write-char
   #:fd-write-string
   #:fd-write-byte
   #:fd-write-bytes
   #:fd-finish-output
   #:fd-after-output
   #:fd-clear-output
   #:fd-transfers-integers-p
   #:fd-file-length
   #:fd-file-position
   #:fd-char-start-position
   #:fd-string-length
   #:fd-close
   #:*stdin*
   #:*stdout*
   #:*stderr*
   #:flush-standard-streams
   #:reset-standard-streams)
  (:documentation
   "File streams over the descriptors of the system interface, and the
standard streams.

A file stream has one buffer, which holds either input read ahead or output
not yet written. Its elements are characters, which it encodes in its
external format (external-formats.lisp); or integers of whole bytes, stored
little-endian; or both, if it was made with the element type :DEFAULT. Its
positions count bytes. The standard streams are UTF-8, and read malformed
input as U+FFFD; on Windows, standard input reads CR LF as a newline. Output
to standard output is written at the end of each line
and before input is read from standard input, output to standard error after
each operation, and other output when the buffer is full, by FINISH-OUTPUT,
and by CLOSE."))

(in-package #:miser-internal/streams/fd)

;;; A file stream's KIND is :CHARACTER, :BINARY, or :BIVALENT, BYTES is the
;;; number of bytes of a binary element, and SIGNED says whether it is signed.
;;; CODEC, NEWLINE, and REPLACEMENT are the parts of its external format. Its
;;; MODE is :READ when the buffer holds the unread input from START to FILL,
;;; :WRITE when it holds the unwritten output below FILL, or NIL. PENDING
;;; holds the characters of a replacement string still to be read. LAST is the
;;; number of bytes of the character read last, which UNREAD-CHAR puts back,
;;; or -1 if it was pending. SAVED holds the unread input and the pending
;;; characters, as a cons, while output to a descriptor that cannot move
;;; back, such as a socket, uses the buffer. RAW-POS is the descriptor's byte
;;; offset, :UNSEEKABLE if it has none, or NIL when unknown. FD is NIL once
;;; the stream is closed.
(defstruct (file-stream (:include stream)
                        (:constructor %make-file-stream
                            (fd direction kind bytes signed element-type pathname buffering
                             buffer cleanup codec newline replacement error-handler out-buffer
                             out-fill-box close-fd owner input-lock close-action))
                        (:copier nil) (:conc-name %file-) (:print-object %print-file-stream))
  fd direction kind bytes signed element-type pathname buffering buffer cleanup
  codec newline replacement error-handler out-buffer out-fill-box close-fd owner input-lock
  close-action (start 0) (fill 0) (mode nil) (pending '()) (last 0) (saved nil) (raw-pos nil))

(defun %call-with-input-lock (lock function wait-p)
  ;; Re-entrant, interrupt-safe acquisition: CAS + ownership recording run with
  ;; interrupts deferred, while PARK waits with interrupts enabled.
  (let ((self (%primitive 'current-thread)))
    (cond ((eql (lock-owner lock) self) (funcall function))
          ((not wait-p)
           (let ((taken nil))
             (unwind-protect
                  (progn
                    (let ((depth (%primitive 'cleanup-depth)))
                      (unwind-protect
                           (progn
                             (%primitive 'set-cleanup-depth (+ depth 1))
                             (setq taken (try-grab-lock lock self)))
                        ;; CLEANUP-END decrements cleanup-depth by 1 afterward.
                        (%primitive 'set-cleanup-depth (+ depth 1))))
                    (when taken
                      (funcall function)))
               (when taken
                 (release-lock lock self)))))
          (t
           (let ((taken nil))
             (unwind-protect
                  (progn
                    (loop
                      (let ((owner nil)
                            (depth (%primitive 'cleanup-depth)))
                        (unwind-protect
                             (progn
                               (%primitive 'set-cleanup-depth (+ depth 1))
                               (setq owner (%primitive 'compare-and-swap lock 1 nil self))
                               (when (null owner)
                                 (setq taken t)))
                          (%primitive 'set-cleanup-depth (+ depth 1)))
                        (when taken (return))
                        (%primitive 'atomic-add lock 2 1)
                        (unwind-protect
                             (%primitive 'park lock 1 owner nil)
                          (%primitive 'atomic-add lock 2 -1))))
                    (funcall function))
               (when taken
                 (release-lock lock self))))))))

(defmacro %with-input-lock ((stream &key (wait-p t)) &body body)
  (let ((lock (gensym "LOCK")))
    `(let ((,lock (%file-input-lock ,stream)))
       (cond (,lock (%call-with-input-lock ,lock (lambda () ,@body) ,wait-p))
             (t ,@body)))))

(defun %out-fill (stream)
  (car (%file-out-fill-box stream)))

(defun (setf %out-fill) (value stream)
  (setf (car (%file-out-fill-box stream)) value))

(defun %print-file-stream (stream output)
  (when *print-readably*
    (error 'print-not-readable :object stream))
  (cond ((%file-pathname stream)
         (format output "#<~S ~S>" (type-of stream) (namestring (%file-pathname stream))))
        (t (format output "#<~S ~X>" (type-of stream) (%primitive 'address stream)))))

(defun fd-open-p (stream)
  "True if the file STREAM's underlying descriptor is still open."
  (let ((owner (%file-owner stream)))
    (cond (owner (funcall (svref owner 0)))
          (t (and (%file-fd stream) t)))))

(defun %check-open (stream)
  (unless (fd-open-p stream)
    (signal-stream-error stream "~S is closed." stream)))

(defmacro %with-stream-fd ((fd-var stream) &body body)
  (let ((s (gensym "STREAM"))
        (owner (gensym "OWNER")))
    `(let* ((,s ,stream)
            (,owner (%file-owner ,s)))
       (cond (,owner
              (let ((,fd-var (funcall (svref ,owner 1) ,s)))
                (unwind-protect (progn ,@body)
                  (funcall (svref ,owner 2)))))
             (t
              (%check-open ,s)
              (let ((,fd-var (%file-fd ,s)))
                ,@body))))))

(defun %os-error (stream code)
  (let ((handler (%file-error-handler stream)))
    (cond (handler (funcall handler stream code))
          (t (signal-stream-error stream "~S: ~A" stream (%primitive 'os-error-message code))))))

(defun %integer-bytes (element-type signed)
  "Return the least number of bytes of the integers, signed if SIGNED, that
include the integer type ELEMENT-TYPE, or NIL if it is unbounded."
  (flet ((fits (bytes)
           (subtypep element-type (list (cond (signed 'signed-byte) (t 'unsigned-byte))
                                        (* 8 bytes)))))
    (let ((high 1))
      (loop
        (when (fits high)
          (return))
        (when (> high (ash 1 20))
          (return-from %integer-bytes nil))
        (setq high (* high 2)))
      ;; HIGH bytes are enough, and LOW bytes are not, unless LOW is 0.
      (let ((low (floor high 2)))
        (loop
          (when (<= (- high low) 1)
            (return high))
          (let ((middle (floor (+ low high) 2)))
            (cond ((fits middle) (setq high middle))
                  (t (setq low middle)))))))))

(defun element-format (element-type)
  "Return the kind of the elements of a file stream of ELEMENT-TYPE, and for
integers, the number of bytes of each and whether it is signed; or signal an
error if file streams do not support ELEMENT-TYPE. The symbols UNSIGNED-BYTE
and SIGNED-BYTE mean bytes."
  (cond ((eq element-type ':default) (values ':bivalent 1 nil))
        ((eq element-type 'unsigned-byte) (values ':binary 1 nil))
        ((eq element-type 'signed-byte) (values ':binary 1 t))
        ((or (eq element-type 'character) (subtypep element-type 'character))
         (values ':character nil nil))
        ((subtypep element-type 'integer)
         (let* ((signed (not (subtypep element-type 'unsigned-byte)))
                (bytes (%integer-bytes element-type signed)))
           (unless bytes
             (error "File streams of ~S are not supported." element-type))
           (values ':binary bytes signed)))
        (t (error "File streams of ~S are not supported." element-type))))

(defun make-fd-stream (fd &key (direction ':input) (element-type 'character) pathname
                            (buffering ':full) (external-format ':default) cleanup
                            error-handler duplex (close-fd t) owner close-action)
  "Return a file stream over the descriptor FD, which reads if DIRECTION is
:INPUT or :IO and writes if it is :OUTPUT or :IO. ELEMENT-TYPE is CHARACTER,
:DEFAULT for characters and bytes both, or a type of integers. PATHNAME is
what PATHNAME returns for the stream. BUFFERING is :FULL; :LINE, to write
output at the end of each line; or :NONE, to write it after each operation.
EXTERNAL-FORMAT designates how characters are encoded. CLOSE calls CLEANUP,
if it is given, with the stream and true if it is aborted. If ERROR-HANDLER is
given, OS read/write failures call it with the stream and negative error code.
If DUPLEX is true, input and output use separate buffers without seeking.
If CLOSE-FD is false, CLOSE invokes CLEANUP without calling OS-CLOSE itself.
OWNER, if given, is a 4-element vector #(open-p acquire release claim-close)
governing shared descriptor lifetime and close serialization. CLOSE-ACTION
marks streams whose normal CLOSE performs a staged filesystem operation."
  (multiple-value-bind (kind bytes signed) (element-format element-type)
    (multiple-value-bind (codec newline replacement) (parse-external-format external-format)
      (let ((size (cond ((eq buffering ':full) 4096) (t 1024))))
        (%make-file-stream fd direction kind bytes signed
                           (cond ((eq kind ':binary)
                                  (list (cond (signed 'signed-byte) (t 'unsigned-byte)) (* 8 bytes)))
                                 ((eq kind ':character) 'character)
                                 (t element-type))
                           pathname buffering
                           (%allocate-vector ':u8-vector size)
                           cleanup codec newline
                           (cond ((stringp replacement) (coerce replacement 'simple-string))
                                 (t replacement))
                           error-handler
                           (and duplex (%allocate-vector ':u8-vector size))
                           (and duplex (cons 0 nil))
                           close-fd
                           owner
                           (and duplex (make-lock))
                           (and close-action t))))))

(defun fd-close-action-p (stream)
  "True if closing STREAM normally performs a staged filesystem operation."
  (%file-close-action stream))

(defun fd-output-buffered-p (stream)
  "True if the file STREAM holds buffered output not yet written."
  (cond ((%file-out-buffer stream) (> (%out-fill stream) 0))
        ((eq (%file-mode stream) ':write) (> (%file-fill stream) 0))
        (t nil)))

(defun file-stream-fd (stream)
  "Return the descriptor of the file STREAM, or NIL if it is closed."
  (and (fd-open-p stream) (%file-fd stream)))

(defun fd-pathname (stream)
  "Return the pathname of the file STREAM, or NIL if it has none."
  (%file-pathname stream))

(defun fd-input-p (stream)
  "True if the file STREAM reads."
  (and (member (%file-direction stream) '(:input :io)) t))

(defun fd-output-p (stream)
  "True if the file STREAM writes."
  (and (member (%file-direction stream) '(:output :io)) t))

(defun fd-binary-p (stream)
  "True if the file STREAM transfers integers."
  (and (%file-bytes stream) t))

(defun fd-element-type (stream)
  "Return the element type of the file STREAM."
  (%file-element-type stream))

(defun fd-external-format (stream)
  "Return the external format of the file STREAM."
  (external-format-designator (%file-codec stream) (%file-newline stream)
                              (%file-replacement stream)))

(defun fd-interactive-p (stream)
  "True if the file STREAM reads from or writes to a terminal."
  (and (fd-open-p stream)
       (null (%file-owner stream))
       (%primitive 'os-terminal-p (%file-fd stream))))

;;;; Buffering

(defun %advance-raw-pos (stream count)
  (let ((pos (%file-raw-pos stream)))
    (when (integerp pos)
      (setf (%file-raw-pos stream) (+ pos count)))))

(defun %forget-raw-pos (stream)
  (unless (eq (%file-raw-pos stream) ':unseekable)
    (setf (%file-raw-pos stream) nil)))

(defun %write-all (stream object start end)
  "Write bytes START to END of OBJECT, a string or u8-vector, to the descriptor
of STREAM."
  (loop
    (when (>= start end)
      (return))
    (let ((count (%with-stream-fd (fd stream)
                   (%write-bytes fd object start end))))
      (cond ((null count))
            ((< count 0) (%os-error stream count))
            ((= count 0) (return))
            (t (%forget-raw-pos stream)
               (setq start (+ start count)))))))

(defun %flush-buffer (stream buffer duplex)
  "Write the buffered output of BUFFER to STREAM, shifting out confirmed bytes
immediately after each write so nested or retried flushes neither lose nor
duplicate output."
  (loop
    (when (and (not duplex) (not (eq (%file-mode stream) ':write)))
      (return))
    (let ((fill (cond (duplex (%out-fill stream))
                      (t (%file-fill stream)))))
      (when (<= fill 0)
        (return))
      (let ((count (%with-stream-fd (fd stream)
                     (%write-bytes fd buffer 0 fill))))
        (cond ((null count))
              ((< count 0) (%os-error stream count))
              ((= count 0) (return))
              (t (%forget-raw-pos stream)
                 (let ((remaining (- fill count)))
                   (when (> remaining 0)
                     (%primitive 'replace-vector buffer 0 buffer count fill))
                   (cond (duplex (setf (%out-fill stream) remaining))
                         (t (setf (%file-fill stream) remaining))))))))))

(defun %flush (stream)
  "Write the buffered output of the file STREAM."
  (cond ((%file-out-buffer stream)
         (when (> (%out-fill stream) 0)
           (%flush-buffer stream (%file-out-buffer stream) t)))
        ((eq (%file-mode stream) ':write)
         (when (> (%file-fill stream) 0)
           (%flush-buffer stream (%file-buffer stream) nil))))
  nil)

(defun %begin-output (stream)
  "Make the buffer of the file STREAM ready for output."
  (cond ((%file-out-buffer stream) (%check-open stream))
        ((not (eq (%file-mode stream) ':write))
         (%check-open stream)
         (let ((start (%file-start stream))
               (fill (%file-fill stream)))
           (when (and (eq (%file-mode stream) ':read) (or (> fill start) (%file-pending stream)))
             ;; Output goes where the reader would have read next. A descriptor
             ;; that cannot move there reads and writes separately, and keeps
             ;; its unread input for the next read.
             (let ((pos (%primitive 'os-seek (%file-fd stream) (- start fill) 1)))
               (cond ((< pos 0)
                      (%forget-raw-pos stream)
                      (let ((unread (%allocate-vector ':u8-vector (- fill start))))
                        (%primitive 'replace-vector unread 0 (%file-buffer stream) start fill)
                        (setf (%file-saved stream) (cons unread (%file-pending stream)))))
                     (t (setf (%file-raw-pos stream) pos))))))
         (setf (%file-mode stream) ':write
               (%file-start stream) 0
               (%file-fill stream) 0
               (%file-pending stream) '()
               (%file-last stream) 0))))

(defun %begin-input (stream)
  "Make the buffer of the file STREAM ready for input."
  (cond ((%file-out-buffer stream) (%check-open stream))
        ((not (eq (%file-mode stream) ':read))
         (%check-open stream)
         (%flush stream)
         (setf (%file-mode stream) ':read
               (%file-start stream) 0
               (%file-fill stream) 0
               (%file-last stream) 0)
         (let ((saved (%file-saved stream)))
           (when saved
             (%primitive 'replace-vector (%file-buffer stream) 0 (car saved) 0
                         (%header-info (car saved)))
             (setf (%file-saved stream) nil
                   (%file-fill stream) (%header-info (car saved))
                   (%file-pending stream) (cdr saved)))))))

(defun %end-buffering (stream)
  "Write the buffered output of the file STREAM, or forget its buffered input."
  (%check-open stream)
  (%flush stream)
  (setf (%file-mode stream) nil
        (%file-start stream) 0
        (%file-fill stream) 0
        (%file-pending stream) '()
        (%file-last stream) 0
        (%file-saved stream) nil)
  (when (%file-out-fill-box stream)
    (setf (%out-fill stream) 0)))

(defun %check-read-eof (stream)
  "If an OS read returned 0 because another thread closed STREAM's owner,
signal the owner's closed-stream error rather than reporting peer EOF."
  (let ((owner (%file-owner stream)))
    (when (and owner (not (funcall (svref owner 0))))
      (funcall (svref owner 1) stream))))

(defun %fill-buffer (stream needed)
  "Read into the buffer of the file STREAM until it holds NEEDED unread bytes,
and return true; or return false if the file ends first."
  (let ((buffer (%file-buffer stream)))
    (when (eql (%file-fd stream) 0)
      (flush-standard-streams))
    (loop
      (let ((start (%file-start stream))
            (fill (%file-fill stream)))
        (when (>= (- fill start) needed)
          (return t))
        (when (> start 0)
          (%primitive 'replace-vector buffer 0 buffer start fill)
          (setq fill (- fill start))
          (setf (%file-start stream) 0
                (%file-fill stream) fill))
        (let ((count (%with-stream-fd (fd stream)
                       (%read-bytes fd buffer fill (%header-info buffer)))))
          ;; A read that an interrupt cut short returns NIL, and is retried
          ;; after the interrupt is handled.
          (cond ((null count))
                ((< count 0) (%os-error stream count))
                ((= count 0)
                 (%check-read-eof stream)
                 (return nil))
                (t (%advance-raw-pos stream count)
                   (setf (%file-fill stream) (+ fill count))
                   (when (and (eql (%file-fd stream) 0)
                              (= (%byte-ref buffer (+ fill count -1)) 10)
                              (fd-interactive-p stream))
                     (%note-echoed-line)))))))))

;;;; Input

(defun %file-read-byte (stream)
  "Return the next byte of the file STREAM, or NIL at end of file."
  (%begin-input stream)
  (setf (%file-last stream) 0)
  (when (or (< (%file-start stream) (%file-fill stream)) (%fill-buffer stream 1))
    (prog1 (%byte-ref (%file-buffer stream) (%file-start stream))
      (setf (%file-start stream) (+ (%file-start stream) 1)))))

(defun %decode-next (stream offset)
  "Decode the encoding that starts OFFSET bytes into the unread input of the
file STREAM, reading more input as needed. Return the character code and the
number of bytes as DECODE-CODE does, or NIL if no bytes are left."
  (let ((needed (+ offset 1))
        (eof nil))
    (loop
      (unless (%fill-buffer stream needed)
        (setq eof t))
      (let ((start (+ (%file-start stream) offset))
            (fill (%file-fill stream)))
        (when (>= start fill)
          (return nil))
        (multiple-value-bind (code size)
            (decode-code (%file-codec stream) (%file-buffer stream) start fill eof)
          (when code
            (return (values code size)))
          (setq needed (+ offset size)))))))

(defun %malformed (stream size)
  "Return the replacement for the SIZE malformed bytes just read from the file
STREAM, or signal a STREAM-DECODING-ERROR."
  (let ((replacement (%file-replacement stream))
        (start (%file-start stream)))
    (cond ((characterp replacement) replacement)
          ((null replacement)
           (error 'stream-decoding-error
                  :stream stream :octets (subseq (%file-buffer stream) (- start size) start)))
          ((= (length replacement) 0) (fd-read-char stream))
          (t (setf (%file-pending stream) (cdr (coerce replacement 'list)))
             (char replacement 0)))))

;;; READ-LINE copies runs of characters from the buffer. A run is unread input up
;;; to a newline, or to a character whose bytes are not the ones it has in a
;;; string, which are UTF-8. FD-READ-CHAR reads what comes between runs, and alone
;;; fills the buffer, so that a line ends at the first end of file it meets.

(declaim (inline %ascii-codec-p))
(defun %ascii-codec-p (codec)
  "True if in CODEC the bytes below #x80 are exactly the ASCII characters."
  (or (eq codec ':utf-8) (eq codec ':latin-1) (eq codec ':ascii)))

(defun %run-end (stream)
  "Return the index in the buffer of the file STREAM of the end of the run,
perhaps empty, that starts its unread input; or NIL if it has no runs."
  (let ((codec (%file-codec stream)))
    (when (and (or (eq (%file-mode stream) ':read)
                   (and (%file-out-buffer stream) (fd-open-p stream)))
               (null (%file-pending stream))
               (%ascii-codec-p codec))
      (let ((buffer (%file-buffer stream))
            (i (%file-start stream))
            (fill (%file-fill stream))
            (crlf (eq (%file-newline stream) ':crlf)))
        (loop
          (when (= i fill)
            (return i))
          (let ((byte (%byte-ref buffer i)))
            (cond ((< 13 byte #x80) (setq i (+ i 1)))
                  ((>= byte #x80)
                   (unless (eq codec ':utf-8)
                     (return i))
                   (multiple-value-bind (code size) (decode-code codec buffer i fill nil)
                     (unless (and code (>= code 0))
                       (return i))
                     (setq i (+ i size))))
                  ((or (= byte 10) (and crlf (= byte 13))) (return i))
                  (t (setq i (+ i 1))))))))))

(defun fd-buffered-line (stream)
  "Read the next line of the file STREAM and return it without its newline, if
one buffered run holds all of it; or else return NIL and read nothing."
  (%with-input-lock (stream)
    (let ((end (%run-end stream)))
      (when end
        (let* ((buffer (%file-buffer stream))
               (start (%file-start stream))
               (left (- (%file-fill stream) end))
               (size (cond ((= left 0) nil)
                           ((= (%byte-ref buffer end) 10) 1)
                           ((and (= (%byte-ref buffer end) 13)
                                 (> left 1)
                                 (= (%byte-ref buffer (+ end 1)) 10))
                            2)
                           (t nil))))
          (when size
            (setf (%file-start stream) (+ end size)
                  (%file-last stream) size)
            (%primitive 'string-from-bytes buffer start end)))))))

(defun fd-read-run (stream builder)
  "Read the run that starts the buffered input of the file STREAM, if there is
one, and add it to BUILDER."
  (%with-input-lock (stream)
    (let ((start (%file-start stream))
          (end (%run-end stream)))
      (when (and end (< start end))
        (builder-add-bytes builder (%file-buffer stream) start end)
        (setf (%file-start stream) end
              (%file-last stream) 0)))))

(defun %scan-characters (codec crlf buffer start fill count)
  "Return the index after the encodings of at most COUNT characters in BUFFER
from START to FILL, up to the first that needs more than decoding, their
number, and the size of the last."
  (let ((i start) (n 0) (size 0))
    (loop
      (when (or (= i fill) (= n count))
        (return))
      (let ((byte (%byte-ref buffer i)))
        (cond ((< byte #x80)
               (when (and crlf (= byte 13))
                 (return))
               (setq size 1))
              ((eq codec ':utf-8)
               (multiple-value-bind (code length) (decode-code codec buffer i fill nil)
                 (unless (and code (>= code 0))
                   (return))
                 (setq size length)))
              (t (return)))
        (setq i (+ i size)
              n (+ n 1))))
    (values i n size)))

(defun fd-read-characters (stream string start end)
  "Copy characters from the buffer of the file STREAM into elements START to END
of the simple STRING, up to the first that needs more than decoding, and return
the index after the last one copied, or NIL if STREAM's encoding always does."
  (%with-input-lock (stream)
    (%begin-input stream)
    (let ((codec (%file-codec stream))
          (buffer (%file-buffer stream))
          (first (%file-start stream)))
      (cond ((not (%ascii-codec-p codec)) nil)
            ((%file-pending stream) start)
            (t (multiple-value-bind (next count size)
                   (%scan-characters codec (eq (%file-newline stream) ':crlf) buffer first
                                     (%file-fill stream) (- end start))
                 (when (> count 0)
                   (%primitive 'replace-vector string start
                               (%primitive 'string-from-bytes buffer first next) 0 count)
                   (setf (%file-start stream) next
                         (%file-last stream) size))
                 (+ start count)))))))

(defun fd-read-char (stream)
  "Return the next character of the file STREAM, or NIL at end of file."
  (%with-input-lock (stream)
    (%begin-input stream)
    (let ((pending (%file-pending stream))
          (start (%file-start stream))
          (buffer (%file-buffer stream)))
      (cond (pending
             (setf (%file-pending stream) (cdr pending)
                   (%file-last stream) -1)
             (car pending))
            ((and (< start (%file-fill stream))
                  (%ascii-codec-p (%file-codec stream))
                  (< (%byte-ref buffer start) #x80)
                  (not (and (= (%byte-ref buffer start) 13)
                            (eq (%file-newline stream) ':crlf))))
             ;; Most characters are ASCII, which needs no decoding.
             (setf (%file-start stream) (+ start 1)
                   (%file-last stream) 1)
             (code-char (%byte-ref buffer start)))
            (t (multiple-value-bind (code size) (%decode-next stream 0)
                 (cond ((null code)
                        (setf (%file-last stream) 0)
                        nil)
                       (t (when (and (eql code 13) (eq (%file-newline stream) ':crlf))
                            (multiple-value-bind (next next-size) (%decode-next stream size)
                              (when (eql next 10)
                                (setq code 10
                                      size (+ size next-size)))))
                          (setf (%file-start stream) (+ (%file-start stream) size)
                                (%file-last stream) size)
                          (cond ((>= code 0) (code-char code))
                                (t (%malformed stream size)))))))))))

(defun fd-unread-char (stream character)
  "Put CHARACTER, the character read last from the file STREAM, back."
  (%with-input-lock (stream)
    (cond ((eql (%file-last stream) -1) (push character (%file-pending stream)))
          (t (setf (%file-start stream) (- (%file-start stream) (%file-last stream))
                   (%file-pending stream) '())))
    (setf (%file-last stream) 0)))

(defun %file-read-element (stream)
  "Return the next integer of the binary or bivalent file STREAM, or NIL at end
of file."
  (let ((bytes (%file-bytes stream))
        (value 0))
    (dotimes (i bytes)
      (let ((byte (%file-read-byte stream)))
        (unless byte
          (return-from %file-read-element nil))
        (setq value (logior value (ash byte (* 8 i))))))
    (cond ((and (%file-signed stream) (logbitp (- (* 8 bytes) 1) value))
           (- value (ash 1 (* 8 bytes))))
          (t value))))

(defun fd-read-byte (stream)
  "Return the next integer of the binary or bivalent file STREAM, or NIL at end
of file."
  (%with-input-lock (stream)
    (cond ((and (eql (%file-bytes stream) 1) (not (%file-signed stream))) (%file-read-byte stream))
          (t (%file-read-element stream)))))

(defun fd-read-bytes (stream vector start end)
  "Read bytes of the file STREAM into elements START to END of the u8-vector
VECTOR, and return the index after the last one read; or return NIL if the
elements of STREAM are not bytes."
  (cond ((not (and (eql (%file-bytes stream) 1) (not (%file-signed stream)))) nil)
        (t (%with-input-lock (stream)
             (%begin-input stream)
             (setf (%file-last stream) 0)
             (let ((buffer (%file-buffer stream))
                   (index start))
               (loop
                 (let ((buffered (min (- end index) (- (%file-fill stream) (%file-start stream)))))
                   (when (> buffered 0)
                     (%primitive 'replace-vector vector index buffer (%file-start stream)
                                 (+ (%file-start stream) buffered))
                     (setf (%file-start stream) (+ (%file-start stream) buffered))
                     (setq index (+ index buffered))))
                 (when (>= index end)
                   (return index))
                 (cond ((>= (- end index) (%header-info buffer))
                        (let ((count (%with-stream-fd (fd stream)
                                       (%read-bytes fd vector index end))))
                          (cond ((null count))
                                ((< count 0) (%os-error stream count))
                                ((= count 0)
                                 (%check-read-eof stream)
                                 (return index))
                                (t (%advance-raw-pos stream count)
                                   (setq index (+ index count))))))
                       ((not (%fill-buffer stream 1)) (return index)))))))))

(defun %input-waiting-p (stream)
  "True if the system says that the descriptor of the file STREAM can be read
without waiting."
  (let ((ready (%with-stream-fd (fd stream)
                 (%primitive 'os-poll (vector fd) 0))))
    (and (simple-vector-p ready) (svref ready 0))))

(defun %buffer-has-char-p (codec crlf replacement buffer start fill)
  "Pure check: true if BUFFER[START..FILL) contains at least one complete
decodable character (respecting CRLF lookahead and empty-string replacement)."
  (let ((pos start)
        (empty-rep (and (stringp replacement) (= (length replacement) 0))))
    (loop
      (when (>= pos fill)
        (return nil))
      (cond ((and (eq codec ':utf-8)
                  (< (%byte-ref buffer pos) #x80)
                  (not (and crlf (= (%byte-ref buffer pos) 13))))
             (return t))
            (t
             (multiple-value-bind (code size)
                 (decode-code codec buffer pos fill nil)
               (unless code
                 (return nil))
               (cond ((and (< code 0) empty-rep)
                      (setq pos (+ pos size)))
                     ((and (eql code 13) crlf)
                      (when (>= (+ pos size) fill)
                        (return nil))
                      (multiple-value-bind (next next-size)
                          (decode-code codec buffer (+ pos size) fill nil)
                        (declare (ignore next-size))
                        (return (and next t))))
                     (t (return t)))))))))

(defun fd-input-buffered-p (stream)
  "True if the file STREAM already has at least one complete element buffered
in memory."
  (%with-input-lock (stream :wait-p nil)
    (let ((kind (%file-kind stream))
          (codec (%file-codec stream))
          (crlf (eq (%file-newline stream) ':crlf))
          (replacement (%file-replacement stream)))
      (cond ((or (%file-out-buffer stream) (eq (%file-mode stream) ':read))
             (cond ((eq kind ':binary)
                    (>= (- (%file-fill stream) (%file-start stream)) (%file-bytes stream)))
                   (t
                    (or (and (%file-pending stream) t)
                        (%buffer-has-char-p codec crlf replacement
                                            (%file-buffer stream) (%file-start stream)
                                            (%file-fill stream))))))
            (t (let ((saved (%file-saved stream)))
                 (and saved
                      (let ((buf (car saved))
                            (len (%header-info (car saved))))
                        (cond ((eq kind ':binary) (>= len (%file-bytes stream)))
                              (t (or (and (cdr saved) t)
                                     (%buffer-has-char-p codec crlf replacement buf 0 len))))))))))))

(defun %compact-preserving-last (stream)
  "Shift unread input in STREAM's buffer toward 0 while preserving the bytes
needed by UNREAD-CHAR (up to %FILE-LAST)."
  (let* ((buffer (%file-buffer stream))
         (start (%file-start stream))
         (fill (%file-fill stream))
         (keep (min start (max 0 (%file-last stream)))))
    (when (> start keep)
      (let ((from (- start keep)))
        (%primitive 'replace-vector buffer 0 buffer from fill)
        (setf (%file-start stream) keep
              (%file-fill stream) (- fill from))))))

(defun %try-char-no-hang (stream consume)
  "Check or read the next character of STREAM without blocking.
When CONSUME is true, return the character, :EOF at end of file, or NIL if
no complete character is available yet. When CONSUME is false, return T if a
complete character is available without blocking, :EOF at end of file, or NIL
if no complete character is available yet."
  (%begin-input stream)
  (let* ((pending (%file-pending stream))
         (buffer (%file-buffer stream))
         (codec (%file-codec stream))
         (crlf (eq (%file-newline stream) ':crlf))
         (replacement (%file-replacement stream))
         (empty-rep (and (stringp replacement) (= (length replacement) 0))))
    (when pending
      (cond (consume
             (setf (%file-pending stream) (cdr pending)
                   (%file-last stream) -1)
             (return-from %try-char-no-hang (car pending)))
            (t (return-from %try-char-no-hang t))))
    (loop
      (let ((start (%file-start stream))
            (fill (%file-fill stream)))
        (when (< start fill)
          (cond ((and (eq codec ':utf-8)
                      (< (%byte-ref buffer start) #x80)
                      (not (and crlf (= (%byte-ref buffer start) 13))))
                 (cond (consume
                        (setf (%file-start stream) (+ start 1)
                              (%file-last stream) 1)
                        (return (code-char (%byte-ref buffer start))))
                       (t (return t))))
                (t
                 (multiple-value-bind (code size)
                     (decode-code codec buffer start fill nil)
                   (when code
                     (cond ((and (< code 0) empty-rep)
                            ;; Empty-string replacement discards malformed bytes without blocking.
                            (setf (%file-start stream) (+ start size))
                            (when consume
                              (setf (%file-last stream) 0)))
                           ((and (eql code 13) crlf)
                            (when (< (+ start size) fill)
                              (multiple-value-bind (next next-size)
                                  (decode-code codec buffer (+ start size) fill nil)
                                (when next
                                  (cond (consume
                                         (when (eql next 10)
                                           (setq code 10
                                                 size (+ size next-size)))
                                         (setf (%file-start stream) (+ start size)
                                               (%file-last stream) size)
                                         (return (code-char code)))
                                        (t (return t)))))))
                           (consume
                            (setf (%file-start stream) (+ start size)
                                  (%file-last stream) size)
                            (return (cond ((>= code 0) (code-char code))
                                          (t (%malformed stream size)))))
                           (t (return t))))))))
        ;; If empty-rep skipped bytes above and more bytes remain, re-check before polling.
        (when (= start (%file-start stream))
          (%compact-preserving-last stream)
          (setq start (%file-start stream)
                fill (%file-fill stream))
          (unless (%input-waiting-p stream)
            (return nil))
          (when (eql (%file-fd stream) 0)
            (flush-standard-streams))
          (let ((count (%with-stream-fd (fd stream)
                         (%read-bytes fd buffer fill (%header-info buffer)))))
            (cond ((null count))
                  ((< count 0) (%os-error stream count))
                  ((= count 0)
                   (%check-read-eof stream)
                   (loop
                     (setq start (%file-start stream)
                           fill (%file-fill stream))
                     (when (>= start fill)
                       (when consume
                         (setf (%file-last stream) 0))
                       (return-from %try-char-no-hang ':eof))
                     (multiple-value-bind (code size)
                         (decode-code codec buffer start fill t)
                       (cond ((null code)
                              (when consume
                                (setf (%file-last stream) 0))
                              (return-from %try-char-no-hang ':eof))
                             ((and (< code 0) empty-rep)
                              (setf (%file-start stream) (+ start size)))
                             (consume
                              (setf (%file-start stream) (+ start size)
                                    (%file-last stream) size)
                              (return-from %try-char-no-hang
                                (cond ((>= code 0) (code-char code))
                                      (t (%malformed stream size)))))
                             (t (return-from %try-char-no-hang t))))))
                  (t (%advance-raw-pos stream count)
                     (setf (%file-fill stream) (+ fill count))
                     (when (and (eql (%file-fd stream) 0)
                                (= (%byte-ref buffer (+ fill count -1)) 10)
                                (fd-interactive-p stream))
                       (%note-echoed-line))))))))))

(defun fd-read-char-no-hang (stream)
  "Return the next character of the file STREAM without blocking, :EOF at end
of file, or NIL if no complete character is available yet."
  (%with-input-lock (stream :wait-p nil)
    (%try-char-no-hang stream t)))

(defun fd-listen-status (stream)
  "Return T if a complete element is available on STREAM without waiting,
:EOF if STREAM is at end of file, or NIL if it would wait for input."
  (%with-input-lock (stream :wait-p nil)
    (cond ((eq (%file-kind stream) ':binary)
           (%begin-input stream)
           (let ((needed (%file-bytes stream))
                 (buffer (%file-buffer stream)))
             (loop
               (let ((start (%file-start stream))
                     (fill (%file-fill stream)))
                 (when (>= (- fill start) needed)
                   (return t))
                 (%compact-preserving-last stream)
                 (setq fill (%file-fill stream))
                 (unless (%input-waiting-p stream)
                   (return nil))
                 (let ((count (%with-stream-fd (fd stream)
                                (%read-bytes fd buffer fill (%header-info buffer)))))
                   (cond ((null count))
                         ((< count 0) (%os-error stream count))
                         ((= count 0)
                          (%check-read-eof stream)
                          (return ':eof))
                         (t (%advance-raw-pos stream count)
                            (setf (%file-fill stream) (+ fill count)))))))))
          (t (%try-char-no-hang stream nil)))))

(defun fd-listen (stream)
  "True if a complete element is available on STREAM without waiting."
  (eq (fd-listen-status stream) t))

(defun fd-clear-input (stream)
  "Discard the buffered input of the file STREAM."
  (%with-input-lock (stream)
    (setf (%file-saved stream) nil)
    (when (or (%file-out-buffer stream) (eq (%file-mode stream) ':read))
      (setf (%file-start stream) (%file-fill stream)
            (%file-pending stream) '()
            (%file-last stream) 0))))

;;;; Output

(defun %file-write-byte (stream byte)
  (%begin-output stream)
  (let ((out (%file-out-buffer stream)))
    (cond (out
           (when (= (%out-fill stream) (%header-info out))
             (%flush stream))
           (%byte-set out (%out-fill stream) byte)
           (setf (%out-fill stream) (+ (%out-fill stream) 1)))
          (t (when (= (%file-fill stream) (%header-info (%file-buffer stream)))
               (%flush stream))
             (%byte-set (%file-buffer stream) (%file-fill stream) byte)
             (setf (%file-fill stream) (+ (%file-fill stream) 1))))))

(defun %encode (stream code replace)
  "Write the encoding of the character code CODE to the file STREAM; if it
cannot be encoded, write the stream's replacement if REPLACE is true and it
has one, or else signal a STREAM-ENCODING-ERROR."
  (%begin-output stream)
  (let* ((out (%file-out-buffer stream))
         (buffer (or out (%file-buffer stream))))
    (when (> (+ (cond (out (%out-fill stream)) (t (%file-fill stream))) 4)
             (%header-info buffer))
      (%flush stream))
    (let* ((pos (cond (out (%out-fill stream)) (t (%file-fill stream))))
           (next (encode-code (%file-codec stream) code buffer pos))
           (replacement (and replace (%file-replacement stream))))
      (cond (next
             (cond (out (setf (%out-fill stream) next))
                   (t (setf (%file-fill stream) next))))
            ((null replacement) (error 'stream-encoding-error :stream stream :code code))
            ((characterp replacement) (%encode stream (char-code replacement) nil))
            (t (dotimes (i (length replacement))
                 (%encode stream (char-code (char replacement i)) nil)))))))

(defun fd-write-char (stream character)
  "Write CHARACTER to the file STREAM."
  (let ((code (char-code character)))
    (cond ((and (= code 10) (eq (%file-newline stream) ':crlf))
           (%encode stream 13 nil)
           (%encode stream 10 nil))
          (t (%encode stream code t)))
    (cond ((= code 10)
           (setf (%file-column stream) 0)
           (when (eq (%file-buffering stream) ':line)
             (%flush stream)))
          (t (setf (%file-column stream) (+ (%file-column stream) 1))))))

(defun %file-write-bytes (stream object start end)
  "Write bytes START to END of the u8-vector OBJECT to the file STREAM."
  (%begin-output stream)
  (let* ((out (%file-out-buffer stream))
         (buffer (or out (%file-buffer stream)))
         (fill (cond (out (%out-fill stream)) (t (%file-fill stream)))))
    (when (> (- end start) (- (%header-info buffer) fill))
      (%flush stream)
      (setq fill 0))
    (cond ((>= (- end start) (%header-info buffer)) (%write-all stream object start end))
          (t (%primitive 'replace-bytes buffer fill object start end)
             (let ((new-fill (+ fill (- end start))))
               (cond (out (setf (%out-fill stream) new-fill))
                     (t (setf (%file-fill stream) new-fill))))))))

(defun %bytes-p (stream string)
  "True if the bytes of STRING are its encoding on the file STREAM."
  (and (eq (%file-newline stream) ':lf)
       (or (eq (%file-codec stream) ':utf-8)
           (and (member (%file-codec stream) '(:latin-1 :ascii))
                (= (%byte-length string) (%header-info string))))))

(defun %advance-column (stream bytes start end ascii-p)
  "Update the column of the file STREAM for writing bytes START to END of the
u8-vector BYTES, which are UTF-8, and ASCII if ASCII-P. Return true if they
include a newline."
  (let ((newline (do ((i (- end 1) (- i 1)))
                     ((< i start) nil)
                   (when (= (%byte-ref bytes i) 10)
                     (return i)))))
    (setf (%file-column stream)
          (let ((from (cond (newline (+ newline 1)) (t start))))
            (+ (cond (newline 0) (t (%file-column stream)))
               (cond (ascii-p (- end from)) (t (utf-8-count bytes from end))))))
    (and newline t)))

(defun %write-utf-8 (stream string start end)
  "Write the UTF-8 encoding of characters START to END of the simple STRING to the
file STREAM, and return true; or return NIL, having written nothing, if they are
not all ASCII and the encoding of STREAM is not UTF-8."
  (%begin-output stream)
  (let* ((out (%file-out-buffer stream))
         (bytes (or out (%file-buffer stream)))
         (from (cond (out (%out-fill stream)) (t (%file-fill stream))))
         (to (%primitive 'encode-string bytes from string start end))
         (large nil)
         (ascii-p nil))
    (when (< to 0)
      (%flush stream)
      (setq from 0
            to (%primitive 'encode-string bytes 0 string start end))
      (when (< to 0)
        (setq large t
              bytes (string-octets string start end)
              to (%header-info bytes))))
    (setq ascii-p (= (- to from) (- end start)))
    (cond ((not (or ascii-p (eq (%file-codec stream) ':utf-8))) nil)
          (t (cond (large (%write-all stream bytes 0 to))
                   (out (setf (%out-fill stream) to))
                   (t (setf (%file-fill stream) to)))
             (when (and (%advance-column stream bytes from to ascii-p)
                        (eq (%file-buffering stream) ':line))
               (%flush stream))
             t))))

(defun fd-write-string (stream string start end)
  "Write characters START to END of the simple STRING to the file STREAM."
  (unless (and (%bytes-p stream string) (%write-utf-8 stream string start end))
    (do ((i start (+ i 1)))
        ((>= i end))
      (fd-write-char stream (schar string i)))))

(defun %encoded-size (stream string replace)
  "Return the number of bytes of the encoding of the simple STRING on the file
STREAM, with the stream's replacement for what cannot be encoded if REPLACE is
true; or NIL if a character cannot be encoded."
  (let ((codec (%file-codec stream))
        (replacement (and replace (%file-replacement stream)))
        (total 0))
    (dotimes (i (%header-info string) total)
      (let* ((code (char-code (schar string i)))
             (size (cond ((and (= code 10) (eq (%file-newline stream) ':crlf))
                          (* 2 (code-size codec 10)))
                         ((code-size codec code))
                         ((characterp replacement) (code-size codec (char-code replacement)))
                         (replacement (%encoded-size stream replacement nil))
                         (t nil))))
        (unless size
          (return nil))
        (setq total (+ total size))))))

(defun fd-string-length (stream string)
  "Return the number of bytes that writing the characters of the simple STRING
to the file STREAM takes, or NIL if they cannot be encoded."
  (cond ((not (%bytes-p stream string)) (%encoded-size stream string t))
        ((eq (%file-codec stream) ':utf-8) (%byte-length string))
        (t (%header-info string))))

(defun fd-write-byte (stream integer)
  "Write INTEGER to the binary or bivalent file STREAM."
  (dotimes (i (%file-bytes stream))
    (%file-write-byte stream (ldb (byte 8 (* 8 i)) integer))))

(defun fd-write-bytes (stream vector start end)
  "Write elements START to END of the u8-vector VECTOR to the file STREAM, and
return true; or return NIL if the elements of STREAM are not bytes."
  (cond ((not (eql (%file-bytes stream) 1)) nil)
        (t (%file-write-bytes stream vector start end)
           (fd-after-output stream)
           t)))

(defun fd-finish-output (stream)
  "Write the buffered output of the file STREAM, if it is open."
  (when (%file-fd stream)
    (%flush stream)))

(defun fd-after-output (stream)
  "Write the buffered output of the file STREAM if it is unbuffered."
  (when (eq (%file-buffering stream) ':none)
    (%flush stream)))

(defun fd-clear-output (stream)
  "Discard the buffered output of the file STREAM."
  (cond ((%file-out-buffer stream) (setf (%out-fill stream) 0))
        ((eq (%file-mode stream) ':write) (setf (%file-fill stream) 0))))

;;;; Files

(defun fd-transfers-integers-p (stream sequence)
  "True if READ-SEQUENCE or WRITE-SEQUENCE of SEQUENCE on the file STREAM
transfers integers rather than characters."
  (case (%file-kind stream)
    ((:binary) t)
    ((:bivalent) (not (stringp sequence)))
    (otherwise nil)))

(defun fd-file-length (stream)
  "Return the length of the file of STREAM in elements, or NIL if it has none."
  (%check-open stream)
  (when (%file-out-buffer stream)
    (return-from fd-file-length nil))
  (%flush stream)
  (let ((size (%primitive 'os-file-size (%file-fd stream))))
    (cond ((< size 0) nil)
          ((eq (%file-kind stream) ':binary) (values (floor size (%file-bytes stream))))
          (t size))))

(declaim (inline %element-bytes))
(defun %element-bytes (stream)
  "Return the number of bytes of a file position of the file STREAM."
  (cond ((eq (%file-kind stream) ':binary) (%file-bytes stream))
        (t 1)))

(defun %stream-position (stream back)
  "Return the position of STREAM in elements, BACK unread bytes before its
current place when reading, or NIL if the descriptor has no position."
  (let ((pos (%file-raw-pos stream)))
    (unless (eq pos ':unseekable)
      (unless (integerp pos)
        (setq pos (%primitive 'os-seek (%file-fd stream) 0 1))
        (setf (%file-raw-pos stream) (cond ((< pos 0) ':unseekable) (t pos))))
      (when (>= pos 0)
        (let ((byte-pos (+ pos
                           (case (%file-mode stream)
                             ((:read) (- (%file-start stream) back (%file-fill stream)))
                             ((:write) (%file-fill stream))
                             (otherwise 0))))
              (bytes (%element-bytes stream)))
          (cond ((eql bytes 1) byte-pos)
                (t (values (floor byte-pos bytes)))))))))

(defun fd-file-position (stream position-p position)
  "Return the position of the file STREAM in elements, or NIL if it has none;
or with POSITION-P, move to POSITION, a nonnegative integer, :START, or :END,
and return true if that could be done."
  (when (%file-out-buffer stream)
    (%check-open stream)
    (return-from fd-file-position nil))
  (cond (position-p
         (let ((offset (cond ((eq position ':start) 0)
                             ((eq position ':end) nil)
                             ((and (integerp position) (>= position 0))
                              (* position (%element-bytes stream)))
                             (t (error 'type-error :datum position
                                                   :expected-type '(or (integer 0)
                                                                    (member :start :end)))))))
           (%end-buffering stream)
           (let ((new-pos (cond (offset (%primitive 'os-seek (%file-fd stream) offset 0))
                                (t (%primitive 'os-seek (%file-fd stream) 0 2)))))
             (cond ((< new-pos 0)
                    (%forget-raw-pos stream)
                    nil)
                   (t (setf (%file-raw-pos stream) new-pos)
                      t)))))
        (t (%check-open stream)
           (%stream-position stream 0))))

(defun fd-char-start-position (stream)
  "Return the position in STREAM of the character just read from it, or NIL."
  (when (and (null (%file-out-buffer stream))
             (cond ((%file-owner stream) (fd-open-p stream))
                   (t (%file-fd stream))))
    (let ((last (%file-last stream)))
      (%stream-position stream (cond ((> last 0) last) (t 0))))))

(defun fd-close (stream abort)
  "Close the file STREAM, discarding its buffered output if ABORT is true."
  (let ((owner (%file-owner stream)))
    (when owner
      ;; Claim close atomically before flushing so concurrent closers or
      ;; COPY-STRUCTURE aliases never double-flush or double-close. If ABORT is
      ;; true while another closer is flushing, invoke the cleanup hook to wake
      ;; and close the underlying owner immediately.
      (unless (funcall (svref owner 3))
        (when abort
          (let ((cleanup (%file-cleanup stream)))
            (when cleanup
              (funcall cleanup stream t))))
        (unless (fd-open-p stream)
          (setf (%file-fd stream) nil
                (%file-mode stream) nil
                (%file-raw-pos stream) nil))
        (return-from fd-close nil)))
    (let ((fd (%file-fd stream))
          (flushed nil)
          (close-code 0))
      (unwind-protect
           (progn
             (cond (abort
                    (setf (%file-mode stream) nil)
                    (when (%file-out-fill-box stream)
                      (setf (%out-fill stream) 0)))
                   (t (%flush stream)))
             (setq flushed t))
        (setf (%file-fd stream) nil
              (%file-mode stream) nil
              (%file-raw-pos stream) nil)
        (when (%file-out-fill-box stream)
          (setf (%out-fill stream) 0))
        (when (and (%file-close-fd stream) fd (> fd 2))
          (setq close-code (%primitive 'os-close fd)))
        (let ((cleanup (%file-cleanup stream)))
          (when cleanup
            (funcall cleanup stream (or abort (not flushed) (< close-code 0))))))
      (when (and flushed (not abort) (< close-code 0))
        (%os-error stream close-code)))))

;;;; The standard streams

(defun %standard-stream (fd direction buffering)
  (%make-file-stream fd direction ':bivalent 1 nil 'character nil buffering
                     (%allocate-vector ':u8-vector 1024) nil ':utf-8 ':lf (code-char #xFFFD)
                     nil nil nil t nil nil nil))

(defvar *stdin* (%standard-stream 0 ':input ':full)
  "The file stream of standard input.")

(defvar *stdout* (%standard-stream 1 ':output ':line)
  "The file stream of standard output.")

(defvar *stderr* (%standard-stream 2 ':output ':none)
  "The file stream of standard error.")

(defun flush-standard-streams ()
  "Write the buffered output of standard output and standard error."
  (%flush *stdout*)
  (%flush *stderr*))

(defun %note-echoed-line ()
  "Note that the terminal echoed a line that standard input read, so that
standard output and standard error, where they write to a terminal, are at the
start of a line."
  (dolist (stream (list *stdout* *stderr*))
    (when (fd-interactive-p stream)
      (setf (%file-column stream) 0))))

(defun reset-standard-streams ()
  "Forget the state of the standard file streams, as when the process starts."
  (dolist (entry (list (cons *stdin* 0) (cons *stdout* 1) (cons *stderr* 2)))
    (let ((stream (car entry)))
      (setf (%file-fd stream) (cdr entry)
            (%file-mode stream) nil
            (%file-start stream) 0
            (%file-fill stream) 0
            (%file-last stream) 0
            (%file-raw-pos stream) nil
            (%stream-column stream) 0
            (%stream-open-p stream) t)))
  ;; Windows ends the lines typed at a console, and those of most text piped
  ;; in, with CR LF.
  (setf (%file-newline *stdin*)
        (cond ((string= (svref (%primitive 'os-machine-info) 0) "windows") ':crlf)
              (t ':lf))))
