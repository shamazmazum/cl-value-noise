(defsystem :cl-value-noise
  :name :cl-value-noise
  :version "0.1"
  :author "Vasily Postnicov <shamaz.mazum at gmail dot com>"
  :description "Three-dimensional value noise"
  :licence "2-clause BSD"
  :pathname "src"
  :serial t
  :depends-on (:serapeum :alexandria)
  :components ((:file "package")
               (:file "constants")
               (:file "value-noise")))

;; For qlot
(defsystem :cl-value-noise/doc
  :name :cl-value-noise/doc
  :depends-on (:codex
               :cl-value-noise))
