(defpackage #:miser-term
  (:use)
  (:export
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
   "Miser's terminal interface: raw virtual-terminal mode, terminal dimensions,
timed raw byte input with resize notification, and Unicode cell display widths.

Saving a world disables raw mode first and leaves the saved world in normal
mode. Normal exit restores the terminal if raw mode is active."))
