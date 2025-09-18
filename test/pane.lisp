;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-pane ()
  (with-objects ()
      ((win window :title "pane | Barium test")
       (vp vpane :parent win :weights (list 1 2 3) :background #x808080)
       (hp1 hpane :parent vp) ;; N.B.: test single child
       (l1 label :parent hp1 :text (random-word) :x-align :center
                 :background (random-color))
       (hp2 hpane :parent vp :weights '(6 4) :background #xc0c0c0)
       (l21 label :parent hp2 :text (random-word) :x-align :center
                  :background (random-color))
       (l22 label :parent hp2 :text (random-word) :x-align :center
                  :background (random-color))
       (hp3 hpane :parent vp :weights '(2 2 1) :background #x404040)
       (l31 label :parent hp3 :text (random-word) :x-align :center
                  :background (random-color))
       (l32 label :parent hp3 :text (random-word) :x-align :center
                  :background (random-color))
       (l33 label :parent hp3 :text (random-word) :x-align :center
                  :background (random-color))
       (close button :parent win :text "Close"))

    (grid-pack win :columns 1 vp close)
    (grid-col-configure win 1 :weight 1 :min-size 500)
    (grid-row-configure win 1 :weight 1 :min-size 400)

    (with-signal close :clicked
      (close-window win))

    (show win)))
