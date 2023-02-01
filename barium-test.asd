(asdf:defsystem #:barium-test
  :license "BSD"
  :version "0.1"
  :description "Tests for Barium: X toolkit with OpenGL support for Common Lisp"
  :author "Tom Szilagyi <tom.szilagyi@altmail.se>"
  :depends-on (:barium :cl-opengl)
  :components
  ((:module "test"
            :serial t
            :components
            ((:file "test")
             (:file "xwin")
             (:file "tree")
             (:file "gears")))))
