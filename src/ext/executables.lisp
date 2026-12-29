(defpackage #:miser-internal/ext/executables
  (:use #:cl)
  (:import-from #:miser-internal/kernel/primitives #:%primitive)
  (:import-from #:miser-internal/pathnames/pathnames #:parse-native-namestring)
  (:export #:write-program)
  (:documentation
   "Executables: WRITE-PROGRAM puts a world's image
into a copy of a VM's executable, in the container of the executable's
format, so that the platform's tools can still sign, verify, and strip it:

  PE (Windows)     The image is in the overlay after the sections, followed
                   by the trailer, and the file is a multiple of 8 bytes
                   long, so that signing appends the certificate table
                   right after the trailer. The VM's certificate table, if
                   any, is dropped and the checksum computed again.
  ELF (Linux)      The image is in an SHT_NOTE section, .note.miser, aligned
                   to 8 bytes as notes are, which strip keeps; the trailer
                   ends it. The image within the note starts at a multiple
                   of SEGMENT-ALIGNMENT, but strip can move it, and then the
                   VM reads the image rather than map it.
  Mach-O (macOS)   The image is in section __miser of segment __MISER, which
                   the VM is linked with, before __LINKEDIT; the segment
                   grows or shrinks, __LINKEDIT and what points into it
                   move, and the program is signed ad hoc, as Apple's linker
                   does, so that it runs on arm64 and codesign can sign it
                   again. Its image is rebased to MACOS-IMAGE-BASE (1 TB),
                   above macOS's GPU reservation.
  Anything else    The image follows the VM, and the trailer ends the file.

The image starts at a multiple of SEGMENT-ALIGNMENT in the file, so that the
VM maps it, is rebased to the format's preferred base (MACOS-IMAGE-BASE for
Mach-O, IMAGE-BASE otherwise), and a trailer of PROGRAM-TRAILER-WORDS words
follows it. A world saved from a running program keeps that program's
preferred base until WRITE-PROGRAM packages it for another format. Only the
VM's part of the executable is copied, never an image in it. The program is
written under another name, made executable, and renamed, so a running
program is never written into."))

(in-package #:miser-internal/ext/executables)

(defconstant +segment-alignment+ #.(miser-internal/layout:constant-value 'miser-internal/layout::segment-alignment))
(defconstant +image-base+ #.(miser-internal/layout:constant-value 'miser-internal/layout::image-base))
(defconstant +macos-image-base+ #.(miser-internal/layout:constant-value 'miser-internal/layout::macos-image-base))
(defconstant +program-magic+ #.(miser-internal/layout:constant-value 'miser-internal/layout::program-magic))
(defconstant +trailer-bytes+
  #.(* 8 (miser-internal/layout:constant-value 'miser-internal/layout::program-trailer-words)))

(defvar *runtime* nil
  "The native namestring of the VM executable that WRITE-PROGRAM copies.")

(defun %fail (message)
  (error "The VM ~A ~A" *runtime* message))

;;;; Bytes

(defun %octets (length)
  (make-array length :element-type '(unsigned-byte 8) :initial-element 0))

(defun %get (bytes offset size)
  "Return the little-endian unsigned integer of SIZE bytes at OFFSET of BYTES."
  (when (> (+ offset size) (length bytes))
    (%fail "is cut short."))
  (let ((value 0))
    (dotimes (i size value)
      (setq value (logior value (ash (aref bytes (+ offset i)) (* 8 i)))))))

(defun %put (bytes offset size value)
  "Store VALUE as a little-endian integer of SIZE bytes at OFFSET of BYTES."
  (when (>= value (ash 1 (* 8 size)))
    (%fail "would make a program too large for its format."))
  (dotimes (i size value)
    (setf (aref bytes (+ offset i)) (ldb (byte 8 (* 8 i)) value))))

(defun %put-big (bytes offset size value)
  "Store VALUE as a big-endian integer of SIZE bytes at OFFSET of BYTES."
  (dotimes (i size value)
    (setf (aref bytes (+ offset i)) (ldb (byte 8 (* 8 (- size i 1))) value))))

(defun %round-up (n alignment)
  (* alignment (ceiling n alignment)))

(defun %join (parts)
  "Return a new byte vector of PARTS in order: each a byte vector, a list of a
byte vector and the start and end of the bytes to take from it, or a number of
zero bytes."
  (flet ((size (part)
           (cond ((integerp part) part)
                 ((consp part) (- (third part) (second part)))
                 (t (length part)))))
    (let ((bytes (%octets (reduce '+ parts :key #'size)))
          (at 0))
      (dolist (part parts bytes)
        (cond ((consp part)
               (replace bytes (first part) :start1 at :start2 (second part) :end2 (third part)))
              ((not (integerp part)) (replace bytes part :start1 at)))
        (incf at (size part))))))

(defun %matches-p (bytes offset string)
  "True if the bytes at OFFSET of BYTES are the character codes of STRING."
  (and (<= (+ offset (length string)) (length bytes))
       (dotimes (i (length string) t)
         (unless (= (aref bytes (+ offset i)) (char-code (char string i)))
           (return nil)))))

(defun %read-file (name)
  "Return the bytes of the file whose native namestring is NAME."
  (with-open-file (stream (parse-native-namestring name) :element-type '(unsigned-byte 8))
    (let ((bytes (%octets (file-length stream))))
      (unless (= (read-sequence bytes stream) (length bytes))
        (error "~A could not be read whole." name))
      bytes)))

(defun %system-error (code)
  (unless (eql code 0)
    (error "~A" (%primitive 'os-error-message code))))

(defun %write-file (name bytes)
  "Write BYTES as the executable file whose native namestring is NAME, under
another name first, which then replaces NAME."
  (let ((temporary (format nil "~A.~D.tmp" name (%primitive 'os-real-time)))
        (done nil))
    (unwind-protect
         (progn
           (with-open-file (stream (parse-native-namestring temporary)
                                   :direction ':output :element-type '(unsigned-byte 8)
                                   :if-exists ':supersede)
             (write-sequence bytes stream))
           (%system-error (%primitive 'os-make-executable temporary))
           (%system-error (%primitive 'os-rename-file temporary name))
           (setq done t))
      (unless done
        (%primitive 'os-delete-file temporary)))))

;;;; The image and its trailer

(defun %payload-end (start prefix-length world)
  "Return where the image goes, and where its trailer does, for a payload at
file offset START whose first PREFIX-LENGTH bytes are taken."
  (let ((image (%round-up (+ start prefix-length) +segment-alignment+)))
    (values image (%round-up (+ image (length world)) 8))))

(defun %payload-length (start prefix-length world)
  (multiple-value-bind (image end) (%payload-end start prefix-length world)
    (declare (ignore image))
    (+ (- end start) +trailer-bytes+)))

(defun %payload (start prefix world)
  "Return the bytes to put at file offset START: PREFIX, zeros, the image WORLD
at the next multiple of SEGMENT-ALIGNMENT, zeros to a multiple of 8 bytes, and
the trailer: PROGRAM-MAGIC, and the distance from the image to the trailer."
  (multiple-value-bind (image end) (%payload-end start (length prefix) world)
    (let ((trailer (%octets +trailer-bytes+)))
      (%put trailer 0 8 +program-magic+)
      (%put trailer 8 8 (- end image))
      (%join (list prefix (- image start (length prefix)) world (- end image (length world))
                   trailer)))))

(defun %image-start (bytes)
  "Return where the image is in BYTES, if they end with a trailer, else NIL."
  (let ((at (- (length bytes) +trailer-bytes+)))
    (when (and (>= at 0) (= (%get bytes at 8) +program-magic+))
      (let ((distance (%get bytes (+ at 8) 8)))
        (and (<= distance at)
             (zerop (mod (- at distance) 8))
             (- at distance))))))

(defun %plain-program (vm world)
  "Return a program of another format: VM, without an image it ends with, and
then the image and its trailer."
  (let ((end (or (%image-start vm) (length vm))))
    (%join (list (list vm 0 end) (%payload end #() world)))))

;;;; PE

(defun %pe-checksum (bytes)
  "Return the PE checksum of BYTES, whose checksum field is 0."
  (let ((sum 0)
        (n (length bytes)))
    (do ((i 0 (+ i 2)))
        ((>= i n))
      (setq sum (+ sum (aref bytes i) (cond ((< (1+ i) n) (ash (aref bytes (1+ i)) 8))
                                            (t 0))))
      (setq sum (+ (logand sum #xFFFF) (ash sum -16))))
    (ldb (byte 32 0) (+ (logand (+ (logand sum #xFFFF) (ash sum -16)) #xFFFF) n))))

(defun %pe-program (vm world)
  "Return a PE program: VM up to the end of its last section, without its
certificate table, and the image in the overlay."
  (let ((pe (%get vm #x3C 4)))
    (unless (%matches-p vm pe (coerce (list #\P #\E (code-char 0) (code-char 0)) 'string))
      (%fail "has a malformed PE header."))
    (let* ((sections (%get vm (+ pe 6) 2))
           (optional (+ pe 24))
           (directories (+ optional (case (%get vm optional 2)
                                      (#x10B 96)
                                      (#x20B 112)
                                      (otherwise (%fail "has an unknown PE optional header.")))))
           (table (+ optional (%get vm (+ pe 20) 2)))
           (end (%get vm (+ optional 60) 4)))
      (dotimes (i sections)
        (let ((section (+ table (* 40 i))))
          (setq end (max end (+ (%get vm (+ section 20) 4) (%get vm (+ section 16) 4))))))
      (when (> end (length vm))
        (%fail "is cut short."))
      (let ((bytes (%join (list (list vm 0 end) (%payload end #() world)))))
        (when (> (%get bytes (- directories 4) 4) 4)
          (%put bytes (+ directories 32) 8 0))
        (%put bytes (+ optional 64) 4 0)
        (%put bytes (+ optional 64) 4 (%pe-checksum bytes))
        bytes))))

;;;; ELF

(defconstant +sht-symtab+ 2)
(defconstant +sht-rela+ 4)
(defconstant +sht-note+ 7)
(defconstant +sht-nobits+ 8)
(defconstant +sht-rel+ 9)
(defconstant +shf-info-link+ #x40)

(defun %without-symbols (headers names-index note link-field)
  "Return the section HEADERS without the symbol table and its string table,
as strip removes them, with the links between the others renumbered, and the
new indices of the section names and of NOTE, the section .note.miser or NIL;
or return them as they were if another section links to those two."
  (let ((removed '()))
    (loop :for header :in headers
          :for i :from 0
          :when (= (%get header 4 4) +sht-symtab+)
            :do (push i removed)
                (unless (= (%get header link-field 4) names-index)
                  (push (%get header link-field 4) removed)))
    (flet ((renumbered (i)
             (- i (count-if (lambda (r) (< r i)) removed)))
           (link-fields (header)
             ;; sh_link, and sh_info if it holds a section's index too.
             (cons link-field (and (or (member (%get header 4 4) (list +sht-rela+ +sht-rel+))
                                       (logtest (%get header 8 4) +shf-info-link+))
                                   (list (+ link-field 4))))))
      (cond ((or (null removed) (member names-index removed) (and note (member note removed))
                 (loop :for header :in headers
                       :for i :from 0
                       :thereis (and (not (member i removed))
                                     (some (lambda (field) (member (%get header field 4) removed))
                                           (link-fields header)))))
             (values headers names-index note))
            (t (values (loop :for header :in headers
                             :for i :from 0
                             :unless (member i removed)
                               :collect (let ((copy (copy-seq header)))
                                          (dolist (field (link-fields header) copy)
                                            (let ((link (%get header field 4)))
                                              (when (< 0 link (length headers))
                                                (%put copy field 4 (renumbered link)))))))
                       (renumbered names-index)
                       (and note (renumbered note))))))))

(defun %elf-program (vm world strip-symbols)
  "Return an ELF program: VM without the section .note.miser, which then holds
the image of WORLD, after the rest of the VM, and is the last section, and
without its symbol table if STRIP-SYMBOLS is true."
  (unless (and (= (%get vm 5 1) 1)
               (case (%get vm 4 1)
                 (1 (= (%get vm #x2E 2) 40))
                 (2 (= (%get vm #x3A 2) 64))))
    (%fail "is not a little-endian ELF file."))
  (let* ((wide (= (%get vm 4 1) 2))
         (width (if wide 8 4))
         (program-offset (%get vm (if wide #x20 #x1C) width))
         (program-size (if wide 56 32))
         (program-count (%get vm (if wide #x38 #x2C) 2))
         (shoff (if wide #x28 #x20))
         (shnum (if wide #x3C #x30))
         (section-offset (%get vm shoff width))
         (section-size (if wide 64 40))
         (count (%get vm shnum 2))
         (names-index (%get vm (+ shnum 2) 2))
         ;; sh_offset, sh_size and sh_link within each section header.
         (offset-field (if wide #x18 #x10))
         (size-field (+ offset-field width))
         (link-field (+ size-field width))
         (headers (loop :for i :below count
                        :collect (let ((at (+ section-offset (* section-size i))))
                                   (%get vm (+ at section-size -1) 1)
                                   (subseq vm at (+ at section-size)))))
         (names (and (< names-index count) (nth names-index headers)))
         (name ".note.miser")
         (note nil)
         (end (max (if wide 64 52) (+ program-offset (* program-size program-count)))))
    (unless names
      (%fail "has no section names."))
    (loop :for header :in headers
          :for i :from 0
          :when (and (= (%get header 4 4) +sht-note+)
                     (%matches-p vm (+ (%get names offset-field width) (%get header 0 4))
                                 (concatenate 'string name (string (code-char 0)))))
            :do (setq note i))
    (when strip-symbols
      (multiple-value-setq (headers names-index note)
        (%without-symbols headers names-index note link-field)))
    (dotimes (i program-count)
      (let ((at (+ program-offset (* program-size i))))
        (setq end (max end (+ (%get vm (+ at width) width) (%get vm (+ at (* 4 width)) width))))))
    (loop :for header :in headers
          :for i :from 0
          :unless (or (eql i note) (= i names-index) (= (%get header 4 4) +sht-nobits+))
            :do (setq end (max end (+ (%get header offset-field width) (%get header size-field width)))))
    (when (> end (length vm))
      (%fail "is cut short."))
    ;; The section names go after the rest, with .note.miser's if they lack
    ;; it, so that nothing after an old .note.miser is copied.
    (let* ((names-start (%get names offset-field width))
           (names-size (%get names size-field width))
           (name-offset (cond (note (%get (nth note headers) 0 4))
                              (t names-size)))
           (new-names (%join (list (list vm names-start (+ names-start names-size))
                                   (cond (note #())
                                         (t (map '(vector (unsigned-byte 8)) 'char-code name)))
                                   (cond (note 0)
                                         (t 1)))))
           (names-end (+ end (length new-names)))
           (start (%round-up names-end 8))
           ;; The note's header, and its name, Miser, padded to 8 bytes, as a
           ;; note aligned to 8 bytes has them.
           (length (%payload-length start 24 world))
           (prefix (%octets 24))
           (header (%octets section-size)))
      (when (> (+ names-start names-size) (length vm))
        (%fail "is cut short."))
      (setf names (copy-seq names))
      (%put names offset-field width end)
      (%put names size-field width (length new-names))
      (setf (nth names-index headers) names)
      (%put prefix 0 4 6)
      (%put prefix 4 4 (- length 24))
      (%put prefix 8 4 1)
      (replace prefix (map '(vector (unsigned-byte 8)) 'char-code "Miser") :start1 12)
      (%put header 0 4 name-offset)
      (%put header 4 4 +sht-note+)
      (%put header offset-field width start)
      (%put header size-field width length)
      (%put header (+ link-field 8) width 8)
      (cond (note (setf (nth note headers) header))
            (t (setq headers (append headers (list header)))))
      (let ((bytes (%join (append (list (list vm 0 end) new-names (- start names-end)
                                        (%payload start prefix world))
                                  headers))))
        (%put bytes shoff width (+ start length))
        (%put bytes shnum 2 (length headers))
        (%put bytes (+ shnum 2) 2 names-index)
        bytes))))

;;;; Mach-O

(defconstant +page-bytes+ 16384
  "The page size of arm64 macOS, a multiple of x86-64's, to which segments are
rounded.")

(defconstant +cpu-type-arm64+ #x0100000C)

(defconstant +lc-code-signature+ #x1D)

(defparameter *linkedit-offsets*
  '((#x2 8 16)                          ; LC_SYMTAB
    (#xB 32 40 48 56 64 72)             ; LC_DYSYMTAB
    (#x22 8 16 24 32 40)                ; LC_DYLD_INFO
    (#x80000022 8 16 24 32 40)          ; LC_DYLD_INFO_ONLY
    (#x1E 8) (#x26 8) (#x29 8) (#x2B 8) (#x2E 8) (#x36 8) (#x37 8) (#x38 8)
    (#x80000033 8) (#x80000034 8))
  "For each load command that points into __LINKEDIT, the offsets of its
32-bit fields that hold file offsets; LC_CODE_SIGNATURE is set apart.")

(defun %segment-name (bytes at)
  "Return the name of the segment or section whose name is at AT of BYTES."
  (let ((end (or (position 0 bytes :start at :end (+ at 16)) (+ at 16))))
    (map 'string 'code-char (subseq bytes at end))))

(defun %macho-commands (vm)
  "Return the offsets of the load commands of VM."
  (let ((at 32)
        (end (+ 32 (%get vm 20 4))))
    (loop :repeat (%get vm 16 4)
          :collect (let ((command at)
                         (size (%get vm (+ at 4) 4)))
                     (when (or (< size 8) (> (+ at size) end))
                       (%fail "has malformed load commands."))
                     (incf at size)
                     command))))

(defun %identifier (name)
  "Return the code signature identifier of the program named NAME: its last
component, as printable ASCII."
  (let ((start (1+ (or (position-if (lambda (c) (member c '(#\/ #\\))) name :from-end t) -1))))
    (map '(vector (unsigned-byte 8))
         (lambda (c) (cond ((<= 33 (char-code c) 126) (char-code c))
                           (t (char-code #\_))))
         (subseq name start))))

(defun %signature-bytes (code-limit identifier)
  "Return the size of an ad hoc signature of CODE-LIMIT bytes: a SuperBlob with
a CodeDirectory, its identifier, and a SHA-256 hash for each 4 KB page."
  (+ 12 8 88 (1+ (length identifier)) (* 32 (ceiling code-limit 4096))))

(defun %sign (bytes code-limit identifier text-offset text-size)
  "Write into BYTES, at CODE-LIMIT, the ad hoc signature of the bytes before it,
as Apple's linker writes one (xnu's osfmk/kern/cs_blobs.h): every page, the
last one partial, is hashed."
  (let* ((size (%signature-bytes code-limit identifier))
         (directory (+ code-limit 20))
         (hashes (+ 88 (length identifier) 1))
         (pages (ceiling code-limit 4096)))
    (%put-big bytes code-limit 4 #xFADE0CC0)  ; CSMAGIC_EMBEDDED_SIGNATURE
    (%put-big bytes (+ code-limit 4) 4 size)
    (%put-big bytes (+ code-limit 8) 4 1)
    (%put-big bytes (+ code-limit 12) 4 0)  ; CSSLOT_CODEDIRECTORY
    (%put-big bytes (+ code-limit 16) 4 20)
    (%put-big bytes directory 4 #xFADE0C02)  ; CSMAGIC_CODEDIRECTORY
    (%put-big bytes (+ directory 4) 4 (- size 20))
    (%put-big bytes (+ directory 8) 4 #x20400)
    (%put-big bytes (+ directory 12) 4 #x20002)  ; CS_ADHOC and CS_LINKER_SIGNED
    (%put-big bytes (+ directory 16) 4 hashes)
    (%put-big bytes (+ directory 20) 4 88)
    (%put-big bytes (+ directory 24) 4 0)
    (%put-big bytes (+ directory 28) 4 pages)
    (%put-big bytes (+ directory 32) 4 code-limit)
    (%put-big bytes (+ directory 36) 1 32)
    (%put-big bytes (+ directory 37) 1 2)  ; CS_HASHTYPE_SHA256
    (%put-big bytes (+ directory 39) 1 12)
    (%put-big bytes (+ directory 64) 8 text-offset)
    (%put-big bytes (+ directory 72) 8 text-size)
    (%put-big bytes (+ directory 80) 8 1)  ; CS_EXECSEG_MAIN_BINARY
    (replace bytes identifier :start1 (+ directory 88))
    (dotimes (page pages bytes)
      (replace bytes (%primitive 'sha256 bytes (* page 4096) (min code-limit (* (1+ page) 4096)))
               :start1 (+ directory hashes (* 32 page))))))

(defun %macho-program (vm world name)
  "Return a Mach-O program: VM, with its segment __MISER, which must come
right before __LINKEDIT, holding the image, and signed ad hoc for arm64 or if
VM was signed."
  (let ((commands (%macho-commands vm))
        (segments '())
        (signature nil))
    (dolist (at commands)
      (case (%get vm at 4)
        (#x19 (push (cons (%segment-name vm (+ at 8)) at) segments))
        (#.+lc-code-signature+ (setq signature at))))
    (let ((miser (cdr (assoc "__MISER" segments :test 'string=)))
          (linkedit (cdr (assoc "__LINKEDIT" segments :test 'string=)))
          (text (cdr (assoc "__TEXT" segments :test 'string=))))
      (unless (and miser linkedit text (>= (%get vm (+ miser 64) 4) 1)
                   (string= (%segment-name vm (+ miser 72)) "__miser"))
        (%fail "has no segment __MISER with a section __miser, or no __TEXT or __LINKEDIT."))
      (let* ((start (%get vm (+ miser 40) 8))
             (old-linkedit (%get vm (+ linkedit 40) 8))
             (body-end (cond (signature (%get vm (+ signature 8) 4))
                             (t (+ old-linkedit (%get vm (+ linkedit 48) 8)))))
             (payload (%payload start #() world))
             (segment-bytes (%round-up (length payload) +page-bytes+))
             (new-linkedit (+ start segment-bytes))
             (delta (- new-linkedit old-linkedit))
             (signed (or signature (= (%get vm 4 4) +cpu-type-arm64+)))
             (signature-offset (+ new-linkedit
                                  (%round-up (- body-end old-linkedit) 16)))
             (identifier (%identifier name))
             (signature-size (cond (signed (%signature-bytes signature-offset identifier))
                                   (t 0)))
             (head (subseq vm 0 start)))
        (when (or (< (+ start (%get vm (+ miser 48) 8)) start)
                  (> (+ start (%get vm (+ miser 48) 8)) old-linkedit)
                  (> body-end (length vm))
                  (< body-end old-linkedit))
          (%fail "does not have __LINKEDIT right after __MISER."))
        (flet ((shift (at)
                 (let ((offset (%get head at 4)))
                   (when (>= offset old-linkedit)
                     (%put head at 4 (+ offset delta))))))
          (dolist (at commands)
            (dolist (field (cdr (assoc (%get head at 4) *linkedit-offsets*)))
              (shift (+ at field)))))
        (when (and signed (not signature))
          (let ((end (+ 32 (%get head 20 4)))
                (room (loop :for i :below (%get head (+ text 64) 4)
                            :for offset := (%get head (+ text 72 (* 80 i) 48) 4)
                            :unless (zerop offset) :minimize offset)))
            (when (> (+ end 16) (or room 0))
              (%fail "has no room for a code signature load command."))
            (%put head end 4 +lc-code-signature+)
            (%put head (+ end 4) 4 16)
            (%put head 16 4 (1+ (%get head 16 4)))
            (%put head 20 4 (+ (%get head 20 4) 16))
            (setq signature end)))
        (when signature
          (%put head (+ signature 8) 4 signature-offset)
          (%put head (+ signature 12) 4 signature-size))
        (let ((old-bytes (%get head (+ miser 32) 8)))
          (%put head (+ miser 32) 8 segment-bytes)
          (%put head (+ miser 48) 8 segment-bytes)
          (%put head (+ miser 72 40) 8 (length payload))
          (%put head (+ miser 72 48) 4 start)
          (%put head (+ linkedit 24) 8 (+ (%get head (+ linkedit 24) 8)
                                           (- segment-bytes old-bytes))))
        (%put head (+ linkedit 40) 8 new-linkedit)
        (%put head (+ linkedit 48) 8 (+ (- signature-offset new-linkedit) signature-size))
        (%put head (+ linkedit 32) 8
              (%round-up (+ (- signature-offset new-linkedit) signature-size) +page-bytes+))
        (let ((bytes (%join (list head payload (- segment-bytes (length payload))
                                  (list vm old-linkedit body-end)
                                  (- signature-offset new-linkedit (- body-end old-linkedit))
                                  signature-size))))
          (when signed
            (%sign bytes signature-offset identifier
                   (%get head (+ text 40) 8) (%get head (+ text 48) 8)))
          bytes)))))

;;;; Writing programs

(defun %format (bytes)
  "Return the format of the executable BYTES: :PE, :ELF, :MACHO, or :PLAIN."
  (let ((magic (cond ((>= (length bytes) 64) (%get bytes 0 4))
                     (t 0))))
    (cond ((= (logand magic #xFFFF) #x5A4D) ':pe)
          ((= magic #x464C457F) ':elf)
          ((= magic #xFEEDFACF) ':macho)
          ((member magic '(#xBEBAFECA #xBFBAFECA))
           (%fail "is a universal binary; use one for a single architecture."))
          (t ':plain))))

(defun %preferred-base (format)
  "Return the preferred image base for an executable of FORMAT."
  (case format
    ((:macho) +macos-image-base+)
    (otherwise +image-base+)))

(defun write-program (name image runtime &key strip-symbols)
  "Write the program whose native namestring is NAME, made of the VM in the
executable whose native namestring is RUNTIME, without any image that it
holds, and the image of the world file whose native namestring is IMAGE,
rebased for RUNTIME's format and placed in its container. If STRIP-SYMBOLS is
true, an ELF program leaves out the VM's symbol table, as strip does. The
program gets every command-line argument. Signal an error if the program
cannot be written."
  (let* ((*runtime* runtime)
         (vm (%read-file runtime))
         (format (%format vm))
         (world (%read-file image))
         (problem (%primitive 'rebase-image world (%preferred-base format))))
    (when problem
      (error "The world ~A cannot be written into a program: ~A" image problem))
    (%write-file name (ecase format
                        (:pe (%pe-program vm world))
                        (:elf (%elf-program vm world strip-symbols))
                        (:macho (%macho-program vm world name))
                        (:plain (%plain-program vm world))))))
