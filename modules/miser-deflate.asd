#+miser
(asdf:defsystem "miser-deflate"
  :description "Miser's DEFLATE, zlib and gzip compression and decompression"
  :perform (asdf:load-op (op system)
             (require "miser-deflate" (asdf:system-relative-pathname system "miser-deflate.tape"))))
