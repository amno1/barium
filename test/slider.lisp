;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(defun entry-convert-rgb-hex (text)
  (handler-case
      (let ((v (parse-integer text :radix 16 :junk-allowed nil)))
        (unless (= (length text) 6)
          (error "length-not-6"))
        (values v t))
    (error () (values "Not a six-digit hex number" nil))))

(define-barium-test test-slider ()
  (with-objects
      ((fnt (make-font :size 16)))
      ((win window :width 650 :height 205 :title "slider | Barium test")

       (canvas canvas :parent win :x 20 :y 20 :width 160 :height 160
                      :border-width 2 :border-color #x000000)

       (rr range :max 255 :step 1 :page 0)
       (rs hslider :parent win :x 220 :y 30 :width 300 :range rr)
       (rl label :parent win :x 540 :y 35 :text "" :font fnt)

       (gr range :max 255 :step 1 :page 0)
       (gs hslider :parent win :x 220 :y 70 :width 300 :range gr)
       (gl label :parent win :x 540 :y 75 :text "" :font fnt)

       (br range :max 255 :step 1 :page 0)
       (bs hslider :parent win :x 220 :y 110 :width 300 :range br)
       (bl label :parent win :x 540 :y 115 :text "" :font fnt)

       (entry entry :parent win :x 340 :y 160 :chars 7 :text ""
                    :font (make-font :family "Liberation Mono" :size 18)
                    :converter #'entry-convert-rgb-hex))

    (flet
        ((update-entry ()
           (let ((r (range-current rr))
                 (g (range-current gr))
                 (b (range-current br)))
             (set-text entry (format nil "~2,'0x~2,'0x~2,'0x" r g b)))))

      (with-signal canvas :draw
        (let ((r (range-current rr))
              (g (range-current gr))
              (b (range-current br)))
          (with-cairo (cr canvas)
            (cairo:set-source-rgb cr (/ r 255) (/ g 255) (/ b 255))
            (cairo:paint cr))))

      (with-signal entry :value-entered
        (let ((color (get-value entry)))
          (set-range-current rr (rgb-red color))
          (set-range-current gr (rgb-green color))
          (set-range-current br (rgb-blue color))
          (redraw canvas)))

      (with-signal rr :value-changed
        (set-text rl (format nil "Red: ~S" (range-current rr)))
        (update-entry)
        (redraw canvas))

      (with-signal gr :value-changed
        (set-text gl (format nil "Green: ~S" (range-current gr)))
        (update-entry)
        (redraw canvas))

      (with-signal br :value-changed
        (set-text bl (format nil "Blue: ~S" (range-current br)))
        (update-entry)
        (redraw canvas))

      (set-range-current rr 128)
      (set-range-current gr 128)
      (set-range-current br 128)
      (update-entry))

    (show win)))


(define-barium-test test-slider-2 ()
  (with-objects
      ((fnt (make-font :size 28)))
      ((win window :title "slider-2 | Barium test")
       (label label :parent win :text "Current: 0" :font fnt
              :y-align :bottom)

       (rr range :min 10 :max 10000 :step 1 :page 0)
       (hslin hslider :parent win :range rr)
       (hslog hslider :parent win :range rr :taper :logarithmic)
       (hslinrev hslider :parent win :range rr :reversed t)
       (hslogrev hslider :parent win :range rr :taper :logarithmic :reversed t)
       (vslin vslider :parent win :range rr)
       (vslog vslider :parent win :range rr :taper :logarithmic)
       (vslinrev vslider :parent win :range rr :reversed t)
       (vslogrev vslider :parent win :range rr :taper :logarithmic :reversed t))

    (grid-row-configure win 1 :margin 10)
    (grid-row-configure win 2 :margin 10)
    (grid-row-configure win 3 :margin 10)
    (grid-row-configure win 4 :margin 10)
    (grid-row-configure win 5 :margin 10 :weight 1)
    (grid-pack win :rows 5
               hslin hslog hslinrev hslogrev label
               (vslin :rowspan 5)
               (vslog :rowspan 5)
               (vslinrev :rowspan 5)
               (vslogrev :rowspan 5))

    (grid-col-configure win 1 :weight 1 :min-size 200)

    (with-signal rr :value-changed
      (set-text label (format nil "Current: ~S" (range-current rr))))

    (show win)))
