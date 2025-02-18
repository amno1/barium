;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package :barium-demo)

(defun bmi-calculator ()
  (with-barium ()
    (with-objects ()
        ((win top-window :title "Calculate your BMI" :width 290 :height 190)
         (entry-h entry :parent win :text "" :chars 4 :x 150 :y 30)
         (entry-w entry :parent win :text "" :chars 4 :x 150 :y 70)
         (calc button :parent win :x 30 :y 120 :padding 8 :text "Calculate")
         (label-bmi label :parent win :x 150 :y 126 :text "" :padding 2
                          :font (make-font :weight :bold))
         (lh label :parent win :x 20 :y 30 :width 120 :text "Height [cm]:"
                   :x-align :right)
         (lw label :parent win :x 20 :y 70 :width 120 :text "Weight [kg]:"
                   :x-align :right))

      (with-signal calc :clicked
        (let* ((*read-eval* nil)
               (hs (get-text entry-h))
               (ws (get-text entry-w))
               (h (/ (read-from-string hs nil nil) 100))
               (w (read-from-string ws nil nil))
               (bmi (/ w (* h h))))
          (set-text label-bmi (format nil "BMI: ~$" bmi))))

      (with-registered-key win '(:control :q) key
        (close-window win))

      (show win)
      (event-loop))))
