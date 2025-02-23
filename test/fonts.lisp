;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-fonts ()
  (with-objects
      ((dpy (ba::context-dpy ba::*context*))
       (screen (ba::context-screen ba::*context*))
       (fnames (xft:list-font-names dpy screen))
       (page-size 25)
       (page 0)
       nrs
       labels)
      ((win window :title "fonts | Barium test")
       (caption label :parent win :padding 8
                      :font (make-font :family "liberation mono")
                      :x-align :center :color #x2020a0 :background #xf0e0d0)
       (prev button :parent win :text "Prev")
       (next button :parent win :text "Next")
       (close button :parent win :text "Close"))

    (flet
        ((update-page ()
           (loop for ix from 0 below page-size do
             (let* ((font-ix (+ (* page page-size) ix))
                    (font (nth font-ix fnames)))
               (set-text caption
                         (format nil "Fonts: Total ~A  Page ~A/~A"
                                 (length fnames)
                                 (1+ page)
                                 (ceiling (/ (length fnames) page-size))))
               (if font
                   (progn
                     (set-text (nth ix nrs) (format nil "~A" font-ix))
                     (set-font (nth ix labels) (make-font :family font))
                     (set-text (nth ix labels) font))
                   (progn
                     (set-text (nth ix nrs) " ")
                     (set-text (nth ix labels) " ")))))))

      ;;(format t "~A~%" fnames)

      (grid-pack win :columns 4
                 (caption :colspan 4) (prev :colspan 2) next close)
      (grid-col-configure-all win :weight 1)
      (grid-col-configure win 1 :weight 0)

      (loop for ix from 0 below page-size do
        (with-objects
            ((row (+ ix 3)))
            ((nr label :parent win :text " " :padding 1
                       :x-align :right :y-align :bottom)
             (label label :parent win :background #xffffff :padding 1
                          :y-align :bottom))
          (setf nrs (append nrs (list nr)))
          (setf labels (append labels (list label)))
          (grid-attach nr row 1)
          (grid-attach label row 2 :colspan 3)
          (grid-row-configure win row :weight 1)))

      (update-page)

      (with-signal prev :clicked
        (when (> page 0)
          (decf page)
          (update-page)))

      (with-signal next :clicked
        (when (< page (1- (ceiling (/ (length fnames) page-size))))
          (incf page)
          (update-page)))

      (with-signal close :clicked
        (close-window win)))

    (show win)))
