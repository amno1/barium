;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(defpackage :barium-test
  (:use #:cl #:barium)
  (:local-nicknames (:ba :barium)
                    (:base :barium-base)
                    (:ba-ext :barium-base.ext)
                    (:cairo :barium.cairo)
                    (:xft :barium.xft)
                    (:xlib :barium.xlib))
  (:export
   #:test-menu
   #:test-window
   #:test-transient-and-popup-window
   #:test-multiple-windows
   #:test-grid #:test-grid-2 #:test-grid-3
   #:test-pane
   #:test-menubar-and-popup
   #:test-container
   #:test-combobox
   #:test-fonts
   #:test-cairo
   #:test-chessboard
   #:test-gl #:test-gl-2
   #:test-gl-array
   #:test-gl-gears
   #:test-gl-shader-vao
   #:test-textview #:test-textedit
   #:test-range #:test-scrollbox
   #:test-slider #:test-slider-2
   #:test-listbox #:test-listbox-2
   #:test-notebook
   #:test-dialog
   #:test-event-loop
   #:test-shell
   #:test-inspector))
