;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-grid ()
  (with-objects ()
      ((win window :title "grid | Barium test")
       (frame label :parent win :text "Frame" :x-align :center)
       (name-label label :parent win :text "Name:")
       (name-entry entry :parent win :text "")
       (cb-1 button :parent win :text "Resize" :background #xffff44)
       (cb-2 button :parent win :text "Move" :background #xff8844)
       (cb-3 button :parent win :text "NOP")
       (ok button :parent win :text "OK")
       (cancel button :parent win :text "Cancel"))

    (grid-attach frame 0 0 :colspan 3 :rowspan 2)
    (grid-attach name-label 0 3 :colspan 2 :margin 3 :margin-y 10)
    (grid-attach name-entry 1 3 :colspan 2 :margin 3)
    (grid-attach cb-1 2 0 :margin 3)
    (grid-attach cb-2 2 1 :margin 3)
    (grid-attach cb-3 2 2)
    (grid-attach ok 2 3)
    (grid-attach cancel 2 4)

    (grid-col-configure-all win :weight 1)
    (grid-col-configure win 3 :weight 3)
    (grid-col-configure win 4 :weight 3)
    (grid-row-configure win 1 :weight 1)

    (bind win 'configure-notify-event #'trace-evt)
    (bind win 'map-notify-event #'trace-evt)
    (bind win 'unmap-notify-event #'trace-evt)
    (bind cancel 'configure-notify-event #'trace-evt)

    (with-signal cb-1 :clicked
      (resize win 300 150))
    (with-signal cb-2 :clicked
      (move win 200 100))
    (with-signal ok :clicked
      (close-window win))

    (show win)))

(define-barium-test test-grid-2 ()
  (with-objects ()
      ((win window :title "grid-2 | Barium test")
       (left button :parent win :text "Left" :background #x88ff66)
       (right button :parent win :text "Right" :background #x88ff66)
       (up button :parent win :text "Up" :background #x88ff66)
       (down button :parent win :text "Down" :background #x88ff66)
       (taller button :parent win :text "Taller" :background #xffff66)
       (shorter button :parent win :text "Shorter" :background #xffff66)
       (slimmer button :parent win :text "Slimmer" :background #xffff66)
       (fatter button :parent win :text "Fatter" :background #xffff66)
       (close button :parent win :text "Close" :background #xffaa88))

    (grid-attach up 1 2 :colspan 3)
    (grid-attach left 2 1 :rowspan 3)
    (grid-attach right 2 5 :rowspan 3)
    (grid-attach down 5 2 :colspan 3)
    (grid-attach taller 2 3)
    (grid-attach slimmer 3 2)
    (grid-attach close 3 3)
    (grid-attach fatter 3 4)
    (grid-attach shorter 4 3)

    (grid-col-configure win 3 :weight 1)
    (grid-row-configure win 3 :weight 1)

    (with-signal left :clicked
      (move win -10 0 :relative))
    (with-signal right :clicked
      (move win 10 0 :relative))
    (with-signal up :clicked
      (move win 0 -10 :relative))
    (with-signal down :clicked
      (move win 0 10 :relative))
    (with-signal taller :clicked
      (resize win 0 10 :relative))
    (with-signal fatter :clicked
      (resize win 10 0 :relative))
    (with-signal slimmer :clicked
      (resize win -10 0 :relative))
    (with-signal shorter :clicked
      (resize win 0 -10 :relative))
    (with-signal close :clicked
      (close-window win))

    (show win)))

(define-barium-test test-grid-3 ()
  (with-objects ()
      ((win window :title "grid-3 | Barium test")
       (l1 label :parent win :text "aspect: 3" :x-align :center :background #xd99dcc)
       (l2 label :parent win :text "aspect: 1" :x-align :center :background #x88ff66)
       (l3 label :parent win :text "~ 1/2" :x-align :center :background #x808080)
       (l4 label :parent win :text "aspect: 3/2" :x-align :center :background #xffa800)
       (close button :parent win :text "Close"))

    (grid-attach l1 1 1 :aspect 3)
    (grid-attach l2 2 1 :aspect 1)
    (grid-attach l3 2 2) ;; N.B.: no aspect here!
    (grid-attach l4 3 2 :colspan 2 :aspect 3/2)
    (grid-attach close 5 1 :colspan 4)

    (grid-col-configure win 1 :weight 1 :min-size 200)
    (grid-col-configure win 2 :weight 1 :min-size 100)
    (grid-col-configure win 3 :weight 1 :min-size 200)
    (grid-col-configure win 4 :weight 1 :min-size 50)
    (grid-row-configure win 1 :weight 1 :min-size 67)
    (grid-row-configure win 2 :weight 1 :min-size 200)
    (grid-row-configure win 3 :weight 1 :min-size 200)
    (grid-row-configure win 4 :weight 1 :min-size 50)

    (with-signal close :clicked
      (close-window win))

    (show win)))
