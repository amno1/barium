;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package :barium-demo)

(defun bmi-calculator ()
  (ba:with-barium ()
    (ba:with-objects ()
        ((win ba:window :title "Calculate your BMI" :width 290 :height 190)
         (entry-h ba:entry :parent win :text "" :x 150 :y 30 :width 100
                           :converter #'ba:entry-convert-number)
         (entry-w ba:entry :parent win :text "" :x 150 :y 70 :width 100
                           :converter #'ba:entry-convert-number)
         (calc ba:button :parent win :x 30 :y 120 :padding 8 :text "Calculate")
         (label-bmi ba:label :parent win :x 150 :y 126 :text "" :padding 2
                             :font (ba:make-font :weight :bold))
         (lh ba:label :parent win :x 20 :y 32 :width 120 :text "Height [cm]:"
                      :x-align :right)
         (lw ba:label :parent win :x 20 :y 72 :width 120 :text "Weight [kg]:"
                      :x-align :right))

      (ba:with-signal calc :clicked
        (let ((h (/ (ba:get-value entry-h) 100))
              (w (ba:get-value entry-w)))
          (ba:set-text label-bmi (format nil "BMI: ~$" (/ w h h)))))

      (ba:with-registered-key win '(:control :q) key
        (ba:close-window win))

      (ba:show win)
      (ba:event-loop))))
