;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(asdf:defsystem #:barium-demo
  :license "MIT"
  :version "0.1"
  :description "Demo programs for Barium, an X toolkit for Common Lisp"
  :author "Tom Szilagyi <tom.szilagyi@altmail.se>"
  :depends-on (:barium
               :cl-opengl :cl-glu
               :cl-portaudio) ;; for tonegen
  :components
  ((:module "demo"
            :serial t
            :components
            ((:file "package")
             (:file "bmi-calculator")
             (:file "tonegen")))))
