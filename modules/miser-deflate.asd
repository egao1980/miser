#+miser
(asdf:defsystem "miser-deflate"
  :description "Miser's DEFLATE, zlib, gzip, and LZ4 compression and decompression"
  :perform (asdf:load-op (op system)
             (require "miser-deflate" (asdf:system-relative-pathname system "miser-deflate.tape"))))
