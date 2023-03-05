(asdf:defsystem #:barium-test
  :license "BSD"
  :version "0.1"
  :description "Test programs for Barium, a Common Lisp toolkit for X and OpenGL"
  :author "Tom Szilagyi <tom.szilagyi@altmail.se>"
  :depends-on (:barium :cl-opengl :cl-glu)
  :components
  ((:module "test"
            :serial t
            :components
            ((:file "package")
             (:file "test-utils")
             (:file "top-window")
             (:file "fonts")
             (:file "chessboard")
             (:file "gl")
             (:file "gl-array")
             (:file "gl-gears")
             (:file "gl-shader-vao")
             (:file "test-menu")))))
