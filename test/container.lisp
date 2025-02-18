;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-container ()
  (with-objects ()
      ((top-win top-window :title "Barium test")

       (c1 container :parent top-win)
       (b1 button :parent c1 :text "1")
       (b2 button :parent c1 :text "2")
       (b3 button :parent c1 :text "3")

       (c2 container :parent top-win)
       (ba button :parent c2 :text "A")
       (bb button :parent c2 :text "B")
       (bc button :parent c2 :text "C")

       (close button :parent top-win :text "Close"))

    (grid-attach c1 1 1)
    (grid-attach c2 1 2)
    (grid-attach close 2 1 :colspan 2)

    (grid-attach b1 1 1)
    (grid-attach b2 1 2)
    (grid-attach b3 1 3)

    (grid-attach ba 1 1)
    (grid-attach bb 2 1)
    (grid-attach bc 3 1)

    (grid-col-configure top-win 1 :weight 1)
    (grid-col-configure top-win 2 :weight 1)
    (grid-row-configure top-win 1 :weight 1)
    (grid-row-configure top-win 2 :weight 0)

    (grid-col-configure c1 1 :weight 1)
    (grid-col-configure c1 2 :weight 1)
    (grid-col-configure c1 3 :weight 1)

    (grid-row-configure c2 1 :weight 1)
    (grid-row-configure c2 2 :weight 1)
    (grid-row-configure c2 3 :weight 1)

    (with-signal close :clicked
      (close-window top-win))

    (show top-win)))
