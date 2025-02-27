;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-range ()
  (with-objects ()
      ((win window :width 700 :height 280 :title "range | Barium test")
       (range range :step 5)
       (label label :parent win :x 20 :y 240 :text (format nil "~S" range)
                    :font (make-font :size 16))
       (zpage-btn button :parent win :x 20 :y 20 :width 125 :text "Zero page!")
       (zmax-btn button :parent win :x 20 :y 60 :width 125 :text "Zero max!")
       (negmin-btn button :parent win :x 20 :y 100 :width 125 :text "Neg min!")
       (hscroll hscrollbar :parent win :x 20 :y 200 :width 260 :height 20 :range range)
       (vscroll vscrollbar :parent win :x 300 :y 20 :width 20 :height 200 :range range))

    (labels
        ((update ()
           (redraw hscroll)
           (redraw vscroll)
           (set-text label (format nil "~S" range))))

      (with-signal range :value-changed
        (set-text label (format nil "~S" range)))

      (with-signal zpage-btn :clicked
        (set-range-page range 0)
        (update))

      (with-signal zmax-btn :clicked
        (set-range-max range 0)
        (update))

      (with-signal negmin-btn :clicked
        (set-range-min range -100)
        (update)))

    (show win)))
