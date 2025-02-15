;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-scrollbar ()
  (let* ((top-win (make-instance 'top-window :title "Barium test"))
         (canvas (make-instance 'canvas :parent top-win :x 0 :y 0
                                        :width 400 :height 400
                                        :buffered t)) ;; for code coverage
         (vscroll (make-instance 'vscrollbar :parent top-win :width 20 :step 5))
         (close (make-instance 'button :parent top-win :text "Close")))

    (flet
        ((update ()
           (with-cairo (cr canvas)

             ;; Scrollbar positions
             (cairo:translate cr 0 (- (y-scroll canvas)))
             ;; Scale to fixed size
             (cairo:scale cr 400 400)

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
             (cairo:set-font-size cr 0.04)
             (with-slots (ba::min ba::max ba::page ba::step ba::current) vscroll
               (let* ((x (+ 0.1 (/ (x-scroll canvas) 400))) ; counter-scroll
                      (y (+ 0.1 (/ (y-scroll canvas) 400))) ;     hack!
                      (txt1 (format nil "v: min:~A max:~A page:~A"
                                    ba::min ba::max ba::page))
                      (txt2 (format nil "step:~A current:~A"
                                    ba::step ba::current)))
                 (cairo:move-to cr x y)
                 (cairo:show-text cr txt1)
                 (incf y 0.05)
                 (cairo:move-to cr x y)
                 (cairo:show-text cr txt2))))))

      (with-signal canvas :draw
        (update)))

    ;; Make the canvas and scrollbar talk to each other
    (vscrollbar-bind vscroll canvas)

    ;; This would normally be an :after set-y-scroll specialized on the widget
    (with-signal vscroll :value-changed
      (redraw canvas))

    (grid-attach canvas 0 0)
    (grid-attach vscroll 0 1)
    (grid-attach close 1 0 :colspan 2)

    (grid-col-configure top-win 0 :weight 1 :min-size 100)
    (grid-col-configure top-win 1 :weight 0 :min-size 10)
    (grid-row-configure top-win 0 :weight 1 :min-size 30)
    (grid-row-configure top-win 1 :weight 0 :min-size 30)

    (show top-win)

    (with-signal close :clicked
      (close-window top-win))))
