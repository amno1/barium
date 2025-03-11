;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-container ()
  (with-objects ()
      ((win window :width 250 :height 200
                   :title "container | Barium test")

       (c1 container :parent win)
       (b1 button :parent c1 :text "1")
       (b2 button :parent c1 :text "2")
       (b3 button :parent c1 :text "3")

       (c2 container :parent win)
       (ba button :parent c2 :text "A")
       (bb button :parent c2 :text "B")
       (bc button :parent c2 :text "C")

       (close button :parent win :text "Close"))

    (grid-pack win :columns 2 c1 c2 (close :colspan 2))
    (grid-pack c1 :columns 3 b1 b2 b3)
    (grid-pack c2 :rows 3 ba bb bc)

    (grid-col-configure-all win :weight 1)
    (grid-row-configure win 1 :weight 1)
    (grid-row-configure win 2 :weight 0)
    (grid-col-configure-all c1 :weight 1)
    (grid-row-configure-all c1 :weight 1)
    (grid-col-configure-all c2 :weight 1)
    (grid-row-configure-all c2 :weight 1)

    (with-signal close :clicked
      (close-window win))

    (show win)))
