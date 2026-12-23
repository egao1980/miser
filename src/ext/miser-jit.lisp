(defpackage #:miser-jit
  (:use)
  (:export
   #:enable-jit
   #:disable-jit
   #:jit-enabled-p
   #:without-jit
   #:clear-cache
   #:compiled-p
   #:debug-info)
  (:documentation
   "Control and inspect native execution of Miser bytecode. This package is
always present. :MISER-JIT in *FEATURES* means the running VM includes the
JIT, not that it is enabled. Without it, the controls have no effect and
the queries return NIL. The cache and settings are not saved in worlds."))
