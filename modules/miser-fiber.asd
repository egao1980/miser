#+miser
(asdf:defsystem "miser-fiber"
  :description "Miser's fibers"
  :depends-on ("miser-thread")
  :perform (asdf:load-op (op system)
             (require "miser-fiber" (asdf:system-relative-pathname system "miser-fiber.tape"))))
