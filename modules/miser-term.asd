#+miser
(asdf:defsystem "miser-term"
  :description "Miser's terminal control, raw input, and display width library"
  :perform (asdf:load-op (op system)
             (require "miser-term" (asdf:system-relative-pathname system "miser-term.tape"))))
