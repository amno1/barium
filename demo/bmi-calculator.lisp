;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package :barium-demo)

(defun bmi-calculator ()
  (with-barium ()
    (let* ((win (make-instance 'top-window :title "Calculate your BMI"
                                           :width 290 :height 190))
           (entry-h (make-instance 'entry :parent win :text "" :chars 4 :x 150 :y 30))
           (entry-w (make-instance 'entry :parent win :text "" :chars 4 :x 150 :y 70))
           (button-calc (make-instance 'button :parent win :x 30 :y 120
                                               :text "Calculate" :padding 8))
           (label-bmi (make-instance 'label :parent win :x 150 :y 126 :text ""
                                            :font (make-font :weight :bold) :padding 2)))

      (make-instance 'label :parent win :x 20 :y 30 :text "Height [cm]:"
                            :width 120 :x-align :right)
      (make-instance 'label :parent win :x 20 :y 70 :text "Weight [kg]:"
                            :width 120 :x-align :right)

      (with-signal button-calc :clicked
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
