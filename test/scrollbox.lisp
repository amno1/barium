;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(defclass my-scrollable-canvas (canvas hscrollable vscrollable)
  ())

(defmethod set-x-scroll :after ((c my-scrollable-canvas) x-scroll)
  (redraw c))
(defmethod set-y-scroll :after ((c my-scrollable-canvas) y-scroll)
  (redraw c))

(defmethod draw ((canvas my-scrollable-canvas))
  (with-cairo (cr canvas)

    ;; Scrollbar positions
    (cairo:translate cr
                     (- (x-scroll canvas))
                     (- (y-scroll canvas)))

    ;; Scale to fixed size
    (cairo:scale cr 600 600)

    ;; Drawing code - first clear the drawing area
    (cairo:set-source-rgb cr 1.0 1.0 1.0)
    (cairo:paint cr)

    ;; Some straight lines
    (cairo:set-source-rgb cr 0.7 0.7 0.7)
    (cairo:move-to cr 0.0 0.0)
    (cairo:line-to cr 1.0 1.0)
    (cairo:move-to cr 1.0 0.0)
    (cairo:line-to cr 0.0 1.0)
    (cairo:set-line-width cr 0.2)
    (cairo:stroke-path cr)

    ;; Some (translucent) rectangles
    (cairo:rectangle cr 0.0 0.0 0.5 0.5)
    (cairo:set-source-rgba cr 1.0 0.0 0.0 0.8)
    (cairo:fill-path cr)

    (cairo:rectangle cr 0.0 0.5 0.5 0.5)
    (cairo:set-source-rgba cr 0.0 1.0 0.0 0.6)
    (cairo:fill-path cr)

    (cairo:rectangle cr 0.5 0.0 0.5 0.5)
    (cairo:set-source-rgba cr 0.0 0.0 1.0 0.4)
    (cairo:fill-path cr)

    ;; Debug Text
    (cairo:set-source-rgb cr 0.0 0.0 0.0)
    (cairo:select-font-face cr "Liberation Mono" :normal :normal)
    (cairo:set-font-size cr 0.03)
    (let ((hrange (get-range (get-hscrollbar (widget-parent canvas)))))
      (with-slots (ba::min ba::max ba::page ba::step ba::current) hrange
        (let* ((x (+ 0.1 (/ (x-scroll canvas) 600))) ; counter-scroll
               (y (+ 0.3 (/ (y-scroll canvas) 600))) ;     hack!
               (txt1 (format nil "h: min:~A max:~A page:~A"
                             ba::min ba::max ba::page))
               (txt2 (format nil "step:~A current:~A"
                             ba::step ba::current)))
          (cairo:move-to cr x y)
          (cairo:show-text cr txt1)
          (incf y 0.05)
          (cairo:move-to cr x y)
          (cairo:show-text cr txt2))))
    (let ((vrange (get-range (get-vscrollbar (widget-parent canvas)))))
      (with-slots (ba::min ba::max ba::page ba::step ba::current) vrange
        (let* ((x (+ 0.1 (/ (x-scroll canvas) 600))) ; counter-scroll
               (y (+ 0.1 (/ (y-scroll canvas) 600))) ;     hack!
               (txt1 (format nil "v: min:~A max:~A page:~A"
                             ba::min ba::max ba::page))
               (txt2 (format nil "step:~A current:~A"
                             ba::step ba::current)))
          (cairo:move-to cr x y)
          (cairo:show-text cr txt1)
          (incf y 0.05)
          (cairo:move-to cr x y)
          (cairo:show-text cr txt2))))))

(define-barium-test test-scrollbox ()
  (with-objects ()
      ((win window :title "scrollbox | Barium test")
       (sbox scrollbox :parent win :width 300 :height 300
                       :hscroll :auto :vscroll :auto)
       (canvas my-scrollable-canvas :parent sbox
                                    :base-width 600 :base-height 600
                                    :buffered t) ;; for code coverage
       (close button :parent win :text "Close"))

    (with-signal close :clicked
      (close-window win))

    (grid-pack win :columns 1 sbox close)
    (grid-col-configure win 1 :weight 1)
    (grid-row-configure win 1 :weight 1)
    (grid-row-configure win 2 :weight 0)

    (show win)))
