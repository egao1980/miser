#+miser
(asdf:defsystem "miser-concurrency"
  :description "Miser's concurrent data structures"
  :depends-on ("miser-thread")
  :perform (asdf:load-op (op system)
             (require "miser-concurrency"
                      (asdf:system-relative-pathname system "miser-concurrency.tape"))))
