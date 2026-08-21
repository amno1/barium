;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(asdf:defsystem #:barium-base
  :license "MIT"
  :version "0.4.1"
  :description "Base library for Barium, an X toolkit for Common Lisp"
  :homepage "https://tomscii.sig7.se/barium"
  :author "Tom Szilagyi <tom.szilagyi@altmail.se>"
  :depends-on (:cffi :cl-ppcre :com.gigamonkeys.pathnames)
  :components
  ((:module "ext"
    :perform (compile-op
              :after (o c)
              (let ((cmd (format nil "make -C ~A" (component-pathname c))))
                (run-program cmd :input nil :output t :error-output t))))
   (:module "base"
    :serial t
    :components
    ((:file "package")
     (:file "posix")
     (:file "barium-ext")
     (:file "utils")
     (:file "event-loop")))))
