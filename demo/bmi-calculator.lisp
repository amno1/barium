;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package :barium-demo)

(defun bmi-calculator ()
  (with-barium ()
    (with-objects ()
        ((win window :title "Calculate your BMI" :width 290 :height 190)
         (entry-h entry :parent win :text "" :x 150 :y 30 :width 100
                        :converter #'entry-convert-number)
         (entry-w entry :parent win :text "" :x 150 :y 70 :width 100
                        :converter #'entry-convert-number)
         (calc button :parent win :x 30 :y 120 :padding 8 :text "Calculate")
         (label-bmi label :parent win :x 150 :y 126 :text "" :padding 2
                          :font (make-font :weight :bold))
         (lh label :parent win :x 20 :y 32 :width 120 :text "Height [cm]:"
                   :x-align :right)
         (lw label :parent win :x 20 :y 72 :width 120 :text "Weight [kg]:"
                   :x-align :right))

      (with-signal calc :clicked
        (let ((h (/ (get-value entry-h) 100))
              (w (get-value entry-w)))
          (set-text label-bmi (format nil "BMI: ~$" (/ w h h)))))

      (with-registered-key win '(:control :q) key
        (close-window win))

      (show win)
      (event-loop))))
