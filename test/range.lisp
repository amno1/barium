;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-range ()
  (with-objects
      ((fnt (make-font :size 16)))
      ((win window :width 700 :height 280 :title "range | Barium test")
       (range range :step 5)
       (label label :parent win :x 20 :y 240 :text (format nil "~S" range) :font fnt)
       (zpage-btn button :parent win :x 20 :y 20 :width 125 :text "Zero page!")
       (zmax-btn button :parent win :x 20 :y 60 :width 125 :text "Zero max!")
       (negmin-btn button :parent win :x 20 :y 100 :width 125 :text "Neg min!")
       (l1 label :parent win :x 20 :y 141 :text "Normal" :font fnt)
       (hs hscrollbar :parent win :x 20 :y 160 :width 260 :height 20 :range range)
       (l2 label :parent win :x 20 :y 181 :text "Reversed" :font fnt)
       (hs2 hscrollbar :parent win :x 20 :y 200 :width 260 :height 20 :range range
                       :reversed t)
       (vs vscrollbar :parent win :x 300 :y 20 :width 20 :height 200 :range range)
       (l3 label :parent win :x 245 :y 20 :text "Normal" :font fnt)
       (vs2 vscrollbar :parent win :x 340 :y 20 :width 20 :height 200 :range range
                       :reversed t)
       (l4 label :parent win :x 365 :y 20 :text "Reversed" :font fnt))

    (labels
        ((update ()
           (redraw hs)
           (redraw hs2)
           (redraw vs)
           (redraw vs2)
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
