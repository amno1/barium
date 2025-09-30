;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(asdf:defsystem #:barium
  :license "MIT"
  :version "0.1"
  :description "An X Window System toolkit for Common Lisp"
  :homepage "https://tomscii.sig7.se/barium"
  :author "Tom Szilagyi <tom.szilagyi@altmail.se>"
  :depends-on (:cffi :cl-ppcre :com.gigamonkeys.pathnames :trivial-garbage)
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
     (:file "pointer")
     (:file "event-source")
     (:file "config-store")
     (:file "widget")
     (:file "scrollable")
     (:file "refresher")
     (:file "event-loop")
     (:file "grid")
     (:file "container")
     (:file "canvas")
     (:file "window")
     (:file "separator")
     (:file "pane")
     (:file "label")
     (:file "button")
     (:file "checkbutton")
     (:file "entry")
     (:file "textview")
     (:file "textedit")
     (:file "range")
     (:file "scrollbar")
     (:file "scrollbox")
     (:file "slider")
     (:file "listbox")
     (:file "combobox")
     (:file "gl-area")
     (:file "dialog")
     (:file "image")
     (:file "notebook")
     (:file "menu-item")
     (:file "menu")
     (:file "menubar-item")
     (:file "menubar")))))
