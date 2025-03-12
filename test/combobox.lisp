;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-combobox ()
  (with-objects
      ()
      ((win window :width 380 :height 200 :title "combobox | Barium test")
       (lxa label :parent win :x 20 :y 20 :text "x-align:" :padding 5)
       (cxa combobox :parent win :x 100 :y 23 :text "left" :editable nil
                     :items `(("left" . :left) ("center" . :center)
                              ("right" . :right)))
       (led label :parent win :x 200 :y 20 :text "editable:" :padding 5)
       (ced combobox :parent win :x 290 :y 23 :text "yes" :editable nil
                     :items `(("yes" . t) ("no" . nil)))
       (add-item button :parent win :x 20 :y 80 :text "Add item")
       (add-10-items button :parent win :x 130 :y 80 :text "Add 10")
       (count-label label :parent win :x 230 :y 85 :text "Count: 10")

       (cb combobox :parent win :x 20 :y 140
                   :items (list "null" (cons "egy" 'ettan) "kettő"
                                (cons "három" 3) (cons "négy" #'cons)
                                (list "fünf" 5 55 555) "fél tucat"
                                (cons "7" #'(lambda (x) (* 2 x)))
                                "åtta" "nine"))
       (close button :parent win :x 300 :y 140 :text "Close"))

    (labels
        ((add-items (n)
           (let ((items (append (get-items cb)
                                (loop for i from 1 to n
                                      collect (random-word)))))
             (set-items cb items)
             (set-text count-label (format nil "Count: ~s" (length items))))))

      (with-signal add-item :clicked
        (add-items 1))
      (with-signal add-10-items :clicked
        (add-items 10)))

    (with-signal cxa :selection-changed
      (set-x-align cb (cdr (get-selected-item cxa))))

    (with-signal ced :selection-changed
      (set-editable cb (cdr (get-selected-item ced))))

    (with-signal cb :selection-changed
      (format t "combobox: selected=~s selected-item=~s~%"
              (get-selected cb) (get-selected-item cb)))

    (with-signal cb :value-entered
      (format t "combobox: value=~s~%" (get-value cb)))

    (with-signal cb :text-changed
      (format t "combobox: text=~s~%" (get-text cb)))

    (with-signal close :clicked
      (close-window win))

    (show win)))
