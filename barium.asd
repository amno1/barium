(asdf:defsystem #:barium
  :license "BSD"
  :version "0.1"
  :description "Common Lisp toolkit for X and OpenGL"
  :author "Tom Szilagyi <tom.szilagyi@altmail.se>"
  :depends-on (:cl-xcb-xlib :trivial-utf-8)
  :components
  ((:module "src"
            :serial t
            :components
            ((:file "package")
             (:file "utils")
             (:file "generics")
             (:file "context")
             (:file "cursor")
             (:file "kbd")
             (:file "xft")
             (:file "widget")
             (:file "event-loop")
             (:file "grid")
             (:file "window")
             (:file "label")
             (:file "button")
             (:file "entry")
             (:file "gl-area")))))
