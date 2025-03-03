;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-listbox ()
  (with-objects
      ()
      ((win window :width 380 :height 320 :title "listbox | Barium test")
       (lb listbox :parent win :x 20 :y 20 :height 280 :stripes t
                   :items (list "null" (cons "egy" 'ettan) "kettő"
                                (cons "három" 3) (cons "négy" #'cons)
                                (list "fünf" 5 55 555) "fél tucat"
                                (cons "7" #'(lambda (x) (* 2 x)))
                                "åtta" "nine"))
       (sml label :parent win :x 120 :y 20 :text "Select mode: :SINGLE")
       (sm-none button :parent win :x 120 :y 50 :text "None")
       (sm-single button :parent win :x 190 :y 50 :text "Single")
       (sm-multiple button :parent win :x 270 :y 50 :text "Multiple")
       (sell label :parent win :x 120 :y 100 :text "Selected: NIL")
       (s1l label :parent win :x 120 :y 130 :text "First:")
       (clear-sel button :parent win :x 120 :y 170 :text "Clear selection")
       (del-sel button :parent win :x 120 :y 215 :text "Delete selected")
       (close button :parent win :x 300 :y 270 :text "Close"))

    (show win)

    (with-signal lb :selection-changed
      (set-text sell (format nil "Selected: ~S" (get-selected lb)))
      (let* ((sel (get-selected lb))
             (s1 (if (consp sel) (car sel) sel)))
        (set-text s1l (format nil "First: ~A"
                              (if s1 (nth s1 (get-items lb)) "")))))

    (with-signal sm-none :clicked
      (set-select-mode lb :none)
      (set-text sml (format nil "Select mode: ~S" (get-select-mode lb))))

    (with-signal sm-single :clicked
      (set-select-mode lb :single)
      (set-text sml (format nil "Select mode: ~S" (get-select-mode lb))))

    (with-signal sm-multiple :clicked
      (set-select-mode lb :multiple)
      (set-text sml (format nil "Select mode: ~S" (get-select-mode lb))))

    (with-signal clear-sel :clicked
      (set-selected lb nil))

    (with-signal del-sel :clicked
      (let* ((sel0 (get-selected lb))
             (sel (if (consp sel0) sel0 (list sel0)))
             (is (get-items lb)))
        (set-items lb (remove-indices is sel))
        (set-selected lb nil)))

    (with-signal close :clicked
      (close-window win))))
