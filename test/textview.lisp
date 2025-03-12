;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-textview ()
  (with-objects ()
      ((win window :width 600 :height 430 :title "textview | Barium test")
       (button-bar container :parent win)
       (lxa label :parent button-bar :text "x-align" :x-align :right :padding 5)
       (cxa combobox :parent button-bar :text "left" :editable nil
            :items `(("left" . :left) ("center" . :center) ("right" . :right)))

       (lya label :parent button-bar :text "y-align" :x-align :right :padding 5)
       (cya combobox :parent button-bar :text "middle" :editable nil
            :items `(("top" . :top) ("middle" . :middle) ("bottom" . :bottom)))

       (lwr label :parent button-bar :text "wrap" :x-align :right :padding 5)
       (cwr combobox :parent button-bar :text "word" :editable nil
            :items `(("none" . :none) ("word" . :word) ("char" . :char)))

       (lpd label :parent button-bar :text "padding" :x-align :right :padding 5)
       (epd entry :parent button-bar :text "4"
                  :converter #'entry-convert-integer)

       (sb scrollbox :parent win :hscroll :auto :vscroll :auto)
       (tv textview :parent sb :background #xffffdd
                    :font (make-font :family "Arial" :size 24))

       (button button :parent win :text "Blah!")
       (close button :parent win :text "Close"))

    (labels
        ((update ()
           (loop repeat (+ 3 (random 6)) do
             (progn
               (if (= 0 (random 10))
                   (set-text tv (format nil "~A~%~A" (get-text tv) (random-word)))
                   (set-text tv (format nil "~A ~A" (get-text tv) (random-word))))))))

      (with-signal button :clicked
        (update)))

    (grid-col-configure button-bar 1 :weight 1)
    (grid-col-configure button-bar 3 :weight 1)
    (grid-pack button-bar :columns 4
               lxa cxa lwr cwr
               lya cya lpd epd)
    (grid-pack win :columns 2
               (button-bar :colspan 2)
               (sb :colspan 2)
               button close)
    (grid-col-configure win 1 :weight 1 :min-size 100)
    (grid-col-configure win 2 :weight 1 :min-size 100)
    (grid-row-configure win 1 :weight 0 :min-size 30)
    (grid-row-configure win 2 :weight 1 :min-size 100)
    (grid-row-configure win 3 :weight 0 :min-size 30)

    (show win)

    (with-signal cxa :selection-changed
      (set-x-align tv (cdr (get-selected-item cxa))))

    (with-signal cya :selection-changed
      (set-y-align tv (cdr (get-selected-item cya))))

    (with-signal cwr :selection-changed
      (set-wrap tv (cdr (get-selected-item cwr))))

    (with-signal epd :value-entered
      (set-padding tv (get-value epd)))

    (with-signal close :clicked
      (close-window win))))
