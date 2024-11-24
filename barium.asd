(asdf:defsystem #:barium
  :license "BSD"
  :version "0.1"
  :description "An X toolkit with OpenGL for Common Lisp"
  :author "Tom Szilagyi <tom.szilagyi@altmail.se>"
  :depends-on (:cffi :trivial-utf-8)
  :components
  ((:module "src"
    :serial t
    :components
    ((:module "bindings"
      :serial t
      :components ((:file "package")
                   (:file "cairo")
                   (:file "posix")
                   (:file "cursorfont")
                   (:file "keysymdef")
                   (:file "xlib")
                   (:file "xft")
                   (:file "glx")))
     (:file "package")
     (:file "utils")
     (:file "generics")
     (:file "context")
     (:file "kbd")
     (:file "widget")
     (:file "refresher")
     (:file "event-loop")
     (:file "grid")
     (:file "canvas")
     (:file "window")
     (:file "xft-drawable")
     (:file "label")
     (:file "button")
     (:file "entry")
     (:file "gl-area")))))
