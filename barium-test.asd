;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(asdf:defsystem #:barium-test
  :license "MIT"
  :version "0.4.3"
  :description "Test programs for Barium, an X toolkit for Common Lisp"
  :author "Tom Szilagyi <tom.szilagyi@altmail.se>"
  :depends-on (:barium :cl-opengl :cl-glu)
  :components
  ((:module "test"
            :serial t
            :components
            ((:file "package")
             (:file "test-utils")
             (:file "window")
             (:file "grid")
             (:file "pane")
             (:file "menu")
             (:file "container")
             (:file "cairo")
             (:file "fonts")
             (:file "chessboard")
             (:file "gl")
             (:file "gl-array")
             (:file "gl-gears")
             (:file "gl-shader-vao")
             (:file "textview")
             (:file "textedit")
             (:file "range")
             (:file "scrollbox")
             (:file "slider")
             (:file "combobox")
             (:file "listbox")
             (:file "notebook")
             (:file "dialog")
             (:file "event-loop")
             (:file "shell")
             (:file "inspector")
             (:file "test-menu")))))
