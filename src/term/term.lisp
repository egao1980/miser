(defpackage #:miser-internal/term/term
  (:use #:cl #:miser-internal/kernel/primitives)
  (:import-from #:miser-internal/kernel/widetags #:+widetag-u8-vector+)
  (:import-from #:miser-internal/kernel/locks #:make-lock #:with-lock)
  (:import-from #:miser-internal/streams/fd #:file-stream-p #:file-stream-fd)
  (:import-from #:miser-internal/kernel/system
                #:*system-init-functions* #:*system-save-functions*)
  (:import-from #:miser-sys #:*exit-hooks*)
  (:import-from #:miser-ext #:lock-package #:unlock-package)
  (:import-from #:miser-term
                #:terminal-p
                #:enable-raw-mode
                #:disable-raw-mode
                #:with-raw-mode
                #:terminal-size
                #:read-bytes
                #:combining-char-p
                #:char-display-width
                #:string-display-width)
  (:documentation
   "Terminal control, raw byte input with resize notification, and Unicode
display widths for MISER-TERM."))

(in-package #:miser-internal/term/term)

;; Allow explicit reloads of miser-term.tape; re-locked at the end.
(unlock-package "MISER-TERM")

;;;; Terminal state and lifecycle

(defvar *raw-mode-lock* (make-lock)
  "Lock serializing raw-mode reference count transitions.")

(defvar *raw-mode-depth* 0
  "Number of active raw-mode scopes entered via ENABLE-RAW-MODE or WITH-RAW-MODE.")

(defun %unwrap-stream (stream)
  "Resolve synonym and two-way streams to their underlying input stream."
  (loop
    (cond ((typep stream 'synonym-stream)
           (setq stream (symbol-value (synonym-stream-symbol stream))))
          ((typep stream 'two-way-stream)
           (setq stream (two-way-stream-input-stream stream)))
          (t (return stream)))))

(defun terminal-p (&optional (stream *standard-input*))
  "True if STREAM (default *STANDARD-INPUT*) is backed by an interactive
terminal or console."
  (let* ((resolved (%unwrap-stream stream))
         (fd (and (file-stream-p resolved) (file-stream-fd resolved))))
    (and fd (%primitive 'os-terminal-p fd) t)))

(defun enable-raw-mode ()
  "Save the current terminal mode and enable raw virtual-terminal mode on
standard input and output, incrementing the active raw-mode nesting depth.
On POSIX, also install a SIGWINCH resize watcher. Return T."
  (let ((depth (%primitive 'cleanup-depth)))
    (unwind-protect
         (progn
           (%primitive 'set-cleanup-depth (+ depth 1))
           (with-lock (*raw-mode-lock*)
             (when (zerop *raw-mode-depth*)
               (let ((code (%primitive 'os-term-enable-raw)))
                 (when (< code 0)
                   (error "Can't enable raw terminal mode: ~A"
                          (%primitive 'os-error-message code)))))
             (setq *raw-mode-depth* (+ *raw-mode-depth* 1))
             t))
      ;; CLEANUP-END decrements cleanup-depth by 1 after this cleanup form.
      (%primitive 'set-cleanup-depth (+ depth 1)))))

(defun disable-raw-mode ()
  "Decrement the active raw-mode nesting depth and, when it reaches zero,
restore the terminal mode saved by ENABLE-RAW-MODE and clean up any resize
watcher. Return T. Safe to call when raw mode is not active."
  (let ((depth (%primitive 'cleanup-depth)))
    (unwind-protect
         (progn
           (%primitive 'set-cleanup-depth (+ depth 1))
           (with-lock (*raw-mode-lock*)
             (when (> *raw-mode-depth* 0)
               (setq *raw-mode-depth* (- *raw-mode-depth* 1))
               (when (zerop *raw-mode-depth*)
                 (let ((code (%primitive 'os-term-disable-raw)))
                   (when (< code 0)
                     (error "Can't disable raw terminal mode: ~A"
                            (%primitive 'os-error-message code))))))
             t))
      (%primitive 'set-cleanup-depth (+ depth 1)))))

(defun %call-with-raw-mode (thunk)
  ;; Defer interrupts across ENABLE-RAW-MODE and recording ownership so an
  ;; asynchronous unwind cannot leave *RAW-MODE-DEPTH* incremented.
  (let ((entered nil))
    (unwind-protect
         (progn
           (let ((depth (%primitive 'cleanup-depth)))
             (unwind-protect
                  (progn
                    (%primitive 'set-cleanup-depth (+ depth 1))
                    (enable-raw-mode)
                    (setq entered t))
               (%primitive 'set-cleanup-depth (+ depth 1))))
           (funcall thunk))
      (when entered
        (ignore-errors (disable-raw-mode))))))

(defmacro with-raw-mode (() &body body)
  "Evaluate BODY with raw terminal mode enabled, restoring the terminal when the
outermost active raw-mode scope exits."
  `(%call-with-raw-mode (lambda () ,@body)))

(defun terminal-size ()
  "Return the terminal dimensions as (VALUES ROWS COLS) in character cells, or
(VALUES NIL NIL) if standard input/output is not a terminal."
  (let ((size (%primitive 'os-term-size)))
    (cond ((simple-vector-p size) (values (svref size 0) (svref size 1)))
          (t (values nil nil)))))

(defun read-bytes (buffer &key (start 0) end timeout)
  "Wait for raw bytes on standard input into BUFFER, a
(SIMPLE-ARRAY (UNSIGNED-BYTE 8) (*)), from START to END, for at most TIMEOUT
seconds (NIL waits indefinitely; 0 polls without blocking). If START equals
END, return (VALUES 0 :DATA) immediately without reading.

Return (VALUES COUNT EVENT) where EVENT is one of:
  :DATA        -- COUNT bytes were stored in BUFFER[START..START+COUNT).
  :RESIZE      -- the terminal was resized (COUNT is 0).
  :TIMEOUT     -- TIMEOUT elapsed with no input (COUNT is 0).
  :EOF         -- standard input reached end of file (COUNT is 0).
  :INTERRUPTED -- the wait was interrupted (COUNT is 0)."
  (unless (= (%type-code buffer) +widetag-u8-vector+)
    (error 'type-error :datum buffer :expected-type '(simple-array (unsigned-byte 8) (*))))
  (let* ((length (%header-info buffer))
         (end (or end length)))
    (unless (and (integerp start) (<= 0 start length))
      (error 'type-error :datum start :expected-type `(integer 0 ,length)))
    (unless (and (integerp end) (<= start end length))
      (error 'type-error :datum end :expected-type `(integer ,start ,length)))
    (let ((timeout-us
            (cond ((null timeout) nil)
                  ((and (realp timeout) (>= timeout 0))
                   (values (round (* timeout 1000000))))
                  (t (error 'type-error :datum timeout :expected-type '(or null (real 0)))))))
      (when (= start end)
        (return-from read-bytes (values 0 ':data)))
      (let ((result (%primitive 'os-term-read buffer start end timeout-us)))
        (cond ((null result) (values 0 ':timeout))
              ((eq result t) (values 0 ':resize))
              ((consp result) (values 0 ':interrupted))
              ((eql result 0) (values 0 ':eof))
              ((> result 0) (values result ':data))
              (t (error "Can't read from terminal: ~A"
                        (%primitive 'os-error-message result))))))))

(defun %force-disable-raw-mode ()
  (with-lock (*raw-mode-lock*)
    (when (> *raw-mode-depth* 0)
      (setq *raw-mode-depth* 0)
      (ignore-errors (%primitive 'os-term-disable-raw)))))

(defun %cleanup-on-exit ()
  (%force-disable-raw-mode))

(defun %reset-for-world-save ()
  (%force-disable-raw-mode))

(defun %init-after-world-load ()
  (setq *raw-mode-depth* 0))

(pushnew '%cleanup-on-exit *exit-hooks*)
(pushnew '%reset-for-world-save *system-save-functions*)
(pushnew '%init-after-world-load *system-init-functions*)

;;;; Unicode display widths
;;;
;;; Sorted inclusive (low high) code point ranges matching Unicode 16.0.0:
;;;   *COMBINING-RANGES*  -- canonical combining class > 0
;;;   *ZERO-WIDTH-RANGES* -- Mn, Me, zero-width Cf, Hangul Jamo medial/final,
;;;                          and canonical combining class > 0
;;;   *WIDE-RANGES*       -- East Asian Wide / Fullwidth (W / F)

(defparameter *combining-ranges*
  #(#x300 #x34E #x350 #x36F #x483 #x487 #x591 #x5BD
    #x5BF #x5BF #x5C1 #x5C2 #x5C4 #x5C5 #x5C7 #x5C7
    #x610 #x61A #x64B #x65F #x670 #x670 #x6D6 #x6DC
    #x6DF #x6E4 #x6E7 #x6E8 #x6EA #x6ED #x711 #x711
    #x730 #x74A #x7EB #x7F3 #x7FD #x7FD #x816 #x819
    #x81B #x823 #x825 #x827 #x829 #x82D #x859 #x85B
    #x897 #x89F #x8CA #x8E1 #x8E3 #x8FF #x93C #x93C
    #x94D #x94D #x951 #x954 #x9BC #x9BC #x9CD #x9CD
    #x9FE #x9FE #xA3C #xA3C #xA4D #xA4D #xABC #xABC
    #xACD #xACD #xB3C #xB3C #xB4D #xB4D #xBCD #xBCD
    #xC3C #xC3C #xC4D #xC4D #xC55 #xC56 #xCBC #xCBC
    #xCCD #xCCD #xD3B #xD3C #xD4D #xD4D #xDCA #xDCA
    #xE38 #xE3A #xE48 #xE4B #xEB8 #xEBA #xEC8 #xECB
    #xF18 #xF19 #xF35 #xF35 #xF37 #xF37 #xF39 #xF39
    #xF71 #xF72 #xF74 #xF74 #xF7A #xF7D #xF80 #xF80
    #xF82 #xF84 #xF86 #xF87 #xFC6 #xFC6 #x1037 #x1037
    #x1039 #x103A #x108D #x108D #x135D #x135F #x1714 #x1715
    #x1734 #x1734 #x17D2 #x17D2 #x17DD #x17DD #x18A9 #x18A9
    #x1939 #x193B #x1A17 #x1A18 #x1A60 #x1A60 #x1A75 #x1A7C
    #x1A7F #x1A7F #x1AB0 #x1ABD #x1ABF #x1ACE #x1B34 #x1B34
    #x1B44 #x1B44 #x1B6B #x1B73 #x1BAA #x1BAB #x1BE6 #x1BE6
    #x1BF2 #x1BF3 #x1C37 #x1C37 #x1CD0 #x1CD2 #x1CD4 #x1CE0
    #x1CE2 #x1CE8 #x1CED #x1CED #x1CF4 #x1CF4 #x1CF8 #x1CF9
    #x1DC0 #x1DFF #x20D0 #x20DC #x20E1 #x20E1 #x20E5 #x20F0
    #x2CEF #x2CF1 #x2D7F #x2D7F #x2DE0 #x2DFF #x302A #x302F
    #x3099 #x309A #xA66F #xA66F #xA674 #xA67D #xA69E #xA69F
    #xA6F0 #xA6F1 #xA806 #xA806 #xA82C #xA82C #xA8C4 #xA8C4
    #xA8E0 #xA8F1 #xA92B #xA92D #xA953 #xA953 #xA9B3 #xA9B3
    #xA9C0 #xA9C0 #xAAB0 #xAAB0 #xAAB2 #xAAB4 #xAAB7 #xAAB8
    #xAABE #xAABF #xAAC1 #xAAC1 #xAAF6 #xAAF6 #xABED #xABED
    #xFB1E #xFB1E #xFE20 #xFE2F #x101FD #x101FD #x102E0 #x102E0
    #x10376 #x1037A #x10A0D #x10A0D #x10A0F #x10A0F #x10A38 #x10A3A
    #x10A3F #x10A3F #x10AE5 #x10AE6 #x10D24 #x10D27 #x10D69 #x10D6D
    #x10EAB #x10EAC #x10EFD #x10EFF #x10F46 #x10F50 #x10F82 #x10F85
    #x11046 #x11046 #x11070 #x11070 #x1107F #x1107F #x110B9 #x110BA
    #x11100 #x11102 #x11133 #x11134 #x11173 #x11173 #x111C0 #x111C0
    #x111CA #x111CA #x11235 #x11236 #x112E9 #x112EA #x1133B #x1133C
    #x1134D #x1134D #x11366 #x1136C #x11370 #x11374 #x113CE #x113D0
    #x11442 #x11442 #x11446 #x11446 #x1145E #x1145E #x114C2 #x114C3
    #x115BF #x115C0 #x1163F #x1163F #x116B6 #x116B7 #x1172B #x1172B
    #x11839 #x1183A #x1193D #x1193E #x11943 #x11943 #x119E0 #x119E0
    #x11A34 #x11A34 #x11A47 #x11A47 #x11A99 #x11A99 #x11C3F #x11C3F
    #x11D42 #x11D42 #x11D44 #x11D45 #x11D97 #x11D97 #x11F41 #x11F42
    #x1612F #x1612F #x16AF0 #x16AF4 #x16B30 #x16B36 #x16FF0 #x16FF1
    #x1BC9E #x1BC9E #x1D165 #x1D169 #x1D16D #x1D172 #x1D17B #x1D182
    #x1D185 #x1D18B #x1D1AA #x1D1AD #x1D242 #x1D244 #x1E000 #x1E006
    #x1E008 #x1E018 #x1E01B #x1E021 #x1E023 #x1E024 #x1E026 #x1E02A
    #x1E08F #x1E08F #x1E130 #x1E136 #x1E2AE #x1E2AE #x1E2EC #x1E2EF
    #x1E4EC #x1E4EF #x1E5EE #x1E5EF #x1E8D0 #x1E8D6 #x1E944 #x1E94A))

(defparameter *zero-width-ranges*
  #(#x300 #x36F #x483 #x489 #x591 #x5BD #x5BF #x5BF
    #x5C1 #x5C2 #x5C4 #x5C5 #x5C7 #x5C7 #x610 #x61A
    #x61C #x61C #x64B #x65F #x670 #x670 #x6D6 #x6DC
    #x6DF #x6E4 #x6E7 #x6E8 #x6EA #x6ED #x711 #x711
    #x730 #x74A #x7A6 #x7B0 #x7EB #x7F3 #x7FD #x7FD
    #x816 #x819 #x81B #x823 #x825 #x827 #x829 #x82D
    #x859 #x85B #x897 #x89F #x8CA #x8E1 #x8E3 #x902
    #x93A #x93A #x93C #x93C #x941 #x948 #x94D #x94D
    #x951 #x957 #x962 #x963 #x981 #x981 #x9BC #x9BC
    #x9C1 #x9C4 #x9CD #x9CD #x9E2 #x9E3 #x9FE #x9FE
    #xA01 #xA02 #xA3C #xA3C #xA41 #xA42 #xA47 #xA48
    #xA4B #xA4D #xA51 #xA51 #xA70 #xA71 #xA75 #xA75
    #xA81 #xA82 #xABC #xABC #xAC1 #xAC5 #xAC7 #xAC8
    #xACD #xACD #xAE2 #xAE3 #xAFA #xAFF #xB01 #xB01
    #xB3C #xB3C #xB3F #xB3F #xB41 #xB44 #xB4D #xB4D
    #xB55 #xB56 #xB62 #xB63 #xB82 #xB82 #xBC0 #xBC0
    #xBCD #xBCD #xC00 #xC00 #xC04 #xC04 #xC3C #xC3C
    #xC3E #xC40 #xC46 #xC48 #xC4A #xC4D #xC55 #xC56
    #xC62 #xC63 #xC81 #xC81 #xCBC #xCBC #xCBF #xCBF
    #xCC6 #xCC6 #xCCC #xCCD #xCE2 #xCE3 #xD00 #xD01
    #xD3B #xD3C #xD41 #xD44 #xD4D #xD4D #xD62 #xD63
    #xD81 #xD81 #xDCA #xDCA #xDD2 #xDD4 #xDD6 #xDD6
    #xE31 #xE31 #xE34 #xE3A #xE47 #xE4E #xEB1 #xEB1
    #xEB4 #xEBC #xEC8 #xECE #xF18 #xF19 #xF35 #xF35
    #xF37 #xF37 #xF39 #xF39 #xF71 #xF7E #xF80 #xF84
    #xF86 #xF87 #xF8D #xF97 #xF99 #xFBC #xFC6 #xFC6
    #x102D #x1030 #x1032 #x1037 #x1039 #x103A #x103D #x103E
    #x1058 #x1059 #x105E #x1060 #x1071 #x1074 #x1082 #x1082
    #x1085 #x1086 #x108D #x108D #x109D #x109D #x1160 #x11FF
    #x135D #x135F #x1712 #x1715 #x1732 #x1734 #x1752 #x1753
    #x1772 #x1773 #x17B4 #x17B5 #x17B7 #x17BD #x17C6 #x17C6
    #x17C9 #x17D3 #x17DD #x17DD #x180B #x180F #x1885 #x1886
    #x18A9 #x18A9 #x1920 #x1922 #x1927 #x1928 #x1932 #x1932
    #x1939 #x193B #x1A17 #x1A18 #x1A1B #x1A1B #x1A56 #x1A56
    #x1A58 #x1A5E #x1A60 #x1A60 #x1A62 #x1A62 #x1A65 #x1A6C
    #x1A73 #x1A7C #x1A7F #x1A7F #x1AB0 #x1ACE #x1B00 #x1B03
    #x1B34 #x1B34 #x1B36 #x1B3A #x1B3C #x1B3C #x1B42 #x1B42
    #x1B44 #x1B44 #x1B6B #x1B73 #x1B80 #x1B81 #x1BA2 #x1BA5
    #x1BA8 #x1BAD #x1BE6 #x1BE6 #x1BE8 #x1BE9 #x1BED #x1BED
    #x1BEF #x1BF3 #x1C2C #x1C33 #x1C36 #x1C37 #x1CD0 #x1CD2
    #x1CD4 #x1CE0 #x1CE2 #x1CE8 #x1CED #x1CED #x1CF4 #x1CF4
    #x1CF8 #x1CF9 #x1DC0 #x1DFF #x200B #x200F #x202A #x202E
    #x2060 #x2064 #x2066 #x206F #x20D0 #x20F0 #x2CEF #x2CF1
    #x2D7F #x2D7F #x2DE0 #x2DFF #x302A #x302F #x3099 #x309A
    #xA66F #xA672 #xA674 #xA67D #xA69E #xA69F #xA6F0 #xA6F1
    #xA802 #xA802 #xA806 #xA806 #xA80B #xA80B #xA825 #xA826
    #xA82C #xA82C #xA8C4 #xA8C5 #xA8E0 #xA8F1 #xA8FF #xA8FF
    #xA926 #xA92D #xA947 #xA951 #xA953 #xA953 #xA980 #xA982
    #xA9B3 #xA9B3 #xA9B6 #xA9B9 #xA9BC #xA9BD #xA9C0 #xA9C0
    #xA9E5 #xA9E5 #xAA29 #xAA2E #xAA31 #xAA32 #xAA35 #xAA36
    #xAA43 #xAA43 #xAA4C #xAA4C #xAA7C #xAA7C #xAAB0 #xAAB0
    #xAAB2 #xAAB4 #xAAB7 #xAAB8 #xAABE #xAABF #xAAC1 #xAAC1
    #xAAEC #xAAED #xAAF6 #xAAF6 #xABE5 #xABE5 #xABE8 #xABE8
    #xABED #xABED #xD7B0 #xD7FF #xFB1E #xFB1E #xFE00 #xFE0F
    #xFE20 #xFE2F #xFEFF #xFEFF #xFFF9 #xFFFB #x101FD #x101FD
    #x102E0 #x102E0 #x10376 #x1037A #x10A01 #x10A03 #x10A05 #x10A06
    #x10A0C #x10A0F #x10A38 #x10A3A #x10A3F #x10A3F #x10AE5 #x10AE6
    #x10D24 #x10D27 #x10D69 #x10D6D #x10EAB #x10EAC #x10EFC #x10EFF
    #x10F46 #x10F50 #x10F82 #x10F85 #x11001 #x11001 #x11038 #x11046
    #x11070 #x11070 #x11073 #x11074 #x1107F #x11081 #x110B3 #x110B6
    #x110B9 #x110BA #x110C2 #x110C2 #x11100 #x11102 #x11127 #x1112B
    #x1112D #x11134 #x11173 #x11173 #x11180 #x11181 #x111B6 #x111BE
    #x111C0 #x111C0 #x111C9 #x111CC #x111CF #x111CF #x1122F #x11231
    #x11234 #x11237 #x1123E #x1123E #x11241 #x11241 #x112DF #x112DF
    #x112E3 #x112EA #x11300 #x11301 #x1133B #x1133C #x11340 #x11340
    #x1134D #x1134D #x11366 #x1136C #x11370 #x11374 #x113BB #x113C0
    #x113CE #x113D0 #x113D2 #x113D2 #x113E1 #x113E2 #x11438 #x1143F
    #x11442 #x11444 #x11446 #x11446 #x1145E #x1145E #x114B3 #x114B8
    #x114BA #x114BA #x114BF #x114C0 #x114C2 #x114C3 #x115B2 #x115B5
    #x115BC #x115BD #x115BF #x115C0 #x115DC #x115DD #x11633 #x1163A
    #x1163D #x1163D #x1163F #x11640 #x116AB #x116AB #x116AD #x116AD
    #x116B0 #x116B7 #x1171D #x1171D #x1171F #x1171F #x11722 #x11725
    #x11727 #x1172B #x1182F #x11837 #x11839 #x1183A #x1193B #x1193E
    #x11943 #x11943 #x119D4 #x119D7 #x119DA #x119DB #x119E0 #x119E0
    #x11A01 #x11A0A #x11A33 #x11A38 #x11A3B #x11A3E #x11A47 #x11A47
    #x11A51 #x11A56 #x11A59 #x11A5B #x11A8A #x11A96 #x11A98 #x11A99
    #x11C30 #x11C36 #x11C38 #x11C3D #x11C3F #x11C3F #x11C92 #x11CA7
    #x11CAA #x11CB0 #x11CB2 #x11CB3 #x11CB5 #x11CB6 #x11D31 #x11D36
    #x11D3A #x11D3A #x11D3C #x11D3D #x11D3F #x11D45 #x11D47 #x11D47
    #x11D90 #x11D91 #x11D95 #x11D95 #x11D97 #x11D97 #x11EF3 #x11EF4
    #x11F00 #x11F01 #x11F36 #x11F3A #x11F40 #x11F42 #x11F5A #x11F5A
    #x13430 #x13440 #x13447 #x13455 #x1611E #x16129 #x1612D #x1612F
    #x16AF0 #x16AF4 #x16B30 #x16B36 #x16F4F #x16F4F #x16F8F #x16F92
    #x16FE4 #x16FE4 #x16FF0 #x16FF1 #x1BC9D #x1BC9E #x1BCA0 #x1BCA3
    #x1CF00 #x1CF2D #x1CF30 #x1CF46 #x1D165 #x1D169 #x1D16D #x1D182
    #x1D185 #x1D18B #x1D1AA #x1D1AD #x1D242 #x1D244 #x1DA00 #x1DA36
    #x1DA3B #x1DA6C #x1DA75 #x1DA75 #x1DA84 #x1DA84 #x1DA9B #x1DA9F
    #x1DAA1 #x1DAAF #x1E000 #x1E006 #x1E008 #x1E018 #x1E01B #x1E021
    #x1E023 #x1E024 #x1E026 #x1E02A #x1E08F #x1E08F #x1E130 #x1E136
    #x1E2AE #x1E2AE #x1E2EC #x1E2EF #x1E4EC #x1E4EF #x1E5EE #x1E5EF
    #x1E8D0 #x1E8D6 #x1E944 #x1E94A #xE0001 #xE0001 #xE0020 #xE007F
    #xE0100 #xE01EF))

(defparameter *wide-ranges*
  #(#x1100 #x115F #x231A #x231B #x2329 #x232A #x23E9 #x23EC
    #x23F0 #x23F0 #x23F3 #x23F3 #x25FD #x25FE #x2614 #x2615
    #x2630 #x2637 #x2648 #x2653 #x267F #x267F #x268A #x268F
    #x2693 #x2693 #x26A1 #x26A1 #x26AA #x26AB #x26BD #x26BE
    #x26C4 #x26C5 #x26CE #x26CE #x26D4 #x26D4 #x26EA #x26EA
    #x26F2 #x26F3 #x26F5 #x26F5 #x26FA #x26FA #x26FD #x26FD
    #x2705 #x2705 #x270A #x270B #x2728 #x2728 #x274C #x274C
    #x274E #x274E #x2753 #x2755 #x2757 #x2757 #x2795 #x2797
    #x27B0 #x27B0 #x27BF #x27BF #x2B1B #x2B1C #x2B50 #x2B50
    #x2B55 #x2B55 #x2E80 #x2E99 #x2E9B #x2EF3 #x2F00 #x2FD5
    #x2FF0 #x303E #x3041 #x3096 #x3099 #x30FF #x3105 #x312F
    #x3131 #x318E #x3190 #x31E5 #x31EF #x321E #x3220 #x3247
    #x3250 #xA48C #xA490 #xA4C6 #xA960 #xA97C #xAC00 #xD7A3
    #xF900 #xFAFF #xFE10 #xFE19 #xFE30 #xFE52 #xFE54 #xFE66
    #xFE68 #xFE6B #xFF01 #xFF60 #xFFE0 #xFFE6 #x16FE0 #x16FE4
    #x16FF0 #x16FF1 #x17000 #x187F7 #x18800 #x18CD5 #x18CFF #x18D08
    #x1AFF0 #x1AFF3 #x1AFF5 #x1AFFB #x1AFFD #x1AFFE #x1B000 #x1B122
    #x1B132 #x1B132 #x1B150 #x1B152 #x1B155 #x1B155 #x1B164 #x1B167
    #x1B170 #x1B2FB #x1D300 #x1D356 #x1D360 #x1D376 #x1F004 #x1F004
    #x1F0CF #x1F0CF #x1F18E #x1F18E #x1F191 #x1F19A #x1F200 #x1F202
    #x1F210 #x1F23B #x1F240 #x1F248 #x1F250 #x1F251 #x1F260 #x1F265
    #x1F300 #x1F320 #x1F32D #x1F335 #x1F337 #x1F37C #x1F37E #x1F393
    #x1F3A0 #x1F3CA #x1F3CF #x1F3D3 #x1F3E0 #x1F3F0 #x1F3F4 #x1F3F4
    #x1F3F8 #x1F43E #x1F440 #x1F440 #x1F442 #x1F4FC #x1F4FF #x1F53D
    #x1F54B #x1F54E #x1F550 #x1F567 #x1F57A #x1F57A #x1F595 #x1F596
    #x1F5A4 #x1F5A4 #x1F5FB #x1F64F #x1F680 #x1F6C5 #x1F6CC #x1F6CC
    #x1F6D0 #x1F6D2 #x1F6D5 #x1F6D7 #x1F6DC #x1F6DF #x1F6EB #x1F6EC
    #x1F6F4 #x1F6FC #x1F7E0 #x1F7EB #x1F7F0 #x1F7F0 #x1F90C #x1F93A
    #x1F93C #x1F945 #x1F947 #x1F9FF #x1FA70 #x1FA7C #x1FA80 #x1FA89
    #x1FA8F #x1FAC6 #x1FACE #x1FADC #x1FADF #x1FAE9 #x1FAF0 #x1FAF8
    #x20000 #x2FFFD #x30000 #x3FFFD))

(defun %in-ranges-p (code table)
  "True if CODE falls within any inclusive [low, high] pair in TABLE."
  (let ((low 0)
        (high (1- (ash (length table) -1))))
    (loop
      (when (> low high)
        (return nil))
      (let* ((mid (ash (+ low high) -1))
             (base (ash mid 1))
             (start (svref table base)))
        (cond ((< code start) (setq high (1- mid)))
              ((> code (svref table (1+ base))) (setq low (1+ mid)))
              (t (return t)))))))

(defun combining-char-p (character)
  "True if CHARACTER is a Unicode combining character (nonzero combining class)."
  (unless (characterp character)
    (error 'type-error :datum character :expected-type 'character))
  (let ((code (char-code character)))
    (and (>= code #x300) (%in-ranges-p code *combining-ranges*))))

(defun char-display-width (character)
  "Return the terminal cell width of CHARACTER: 0 for control, combining, and
zero-width characters, 2 for East Asian Wide and Fullwidth characters, and 1
otherwise."
  (unless (characterp character)
    (error 'type-error :datum character :expected-type 'character))
  (let ((code (char-code character)))
    (cond ((or (< code 32) (<= #x7F code #x9F)) 0)
          ((< code #x300) 1)
          ((%in-ranges-p code *zero-width-ranges*) 0)
          ((and (>= code #x1100) (%in-ranges-p code *wide-ranges*)) 2)
          (t 1))))

(defun string-display-width (string &key (start 0) end)
  "Return the total terminal cell width of characters START to END of STRING."
  (unless (stringp string)
    (error 'type-error :datum string :expected-type 'string))
  (let* ((length (length string))
         (end (or end length)))
    (unless (and (integerp start) (<= 0 start length))
      (error 'type-error :datum start :expected-type `(integer 0 ,length)))
    (unless (and (integerp end) (<= start end length))
      (error 'type-error :datum end :expected-type `(integer ,start ,length)))
    (let ((total 0))
      (do ((i start (1+ i)))
          ((>= i end) total)
        (setq total (+ total (char-display-width (char string i))))))))

(lock-package "MISER-TERM")
(provide "miser-term")
(provide "MISER-TERM")
