(asdf:defsystem #:barium
  :license "BSD"
  :version "0.1"
  :description "X toolkit with OpenGL support for Common Lisp"
  :author "Tom Szilagyi <tom.szilagyi@altmail.se>"
  :depends-on (:cl-xcb-xlib)
  :components
  ((:module "src"
            :serial t
            :components
            ((:file "package")
             (:file "utils")
             (:file "generics")
             (:file "context")
             (:file "widget")
             (:file "event-loop")
             (:file "grid")
             (:file "window")
             (:file "label")
             (:file "button")
             (:file "gl-area")))))
