;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-scrollbox ()
  (let* ((top-win (make-instance 'top-window :title "Barium test"))
         (sbox (make-instance 'scrollbox :parent top-win
                                         :width 420 :height 420
                                         :hscroll t :vscroll t :sb-size 20))
         (hscroll (get-hscrollbar sbox)) ; Normally not needed...
         (vscroll (get-vscrollbar sbox)) ;     but provided
         (canvas (make-instance 'canvas :parent sbox
                                        :base-width 400 :base-height 400
                                        :buffered t)) ;; for code coverage
         (close (make-instance 'button :parent top-win :text "Close")))

    (flet
        ((update ()
           (with-cairo (cr canvas)

             ;; Scrollbar positions
             (cairo:translate cr
                              (- (x-scroll canvas))
                              (- (y-scroll canvas)))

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
             (with-slots (ba::min ba::max ba::page ba::step ba::current) hscroll
               (let* ((x (+ 0.1 (/ (x-scroll canvas) 400))) ; counter-scroll
                      (y (+ 0.3 (/ (y-scroll canvas) 400))) ;     hack!
                      (txt1 (format nil "h: min:~A max:~A page:~A"
                                    ba::min ba::max ba::page))
                      (txt2 (format nil "step:~A current:~A"
                                    ba::step ba::current)))
                 (cairo:move-to cr x y)
                 (cairo:show-text cr txt1)
                 (incf y 0.05)
                 (cairo:move-to cr x y)
                 (cairo:show-text cr txt2)))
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

    ;; Add the canvas as client to the scrollbar
    (set-client sbox canvas)

    ;; These would normally be :after set-{x,y}-scroll methods
    ;; specialized on the client widget
    (with-signal hscroll :value-changed
      (redraw canvas))
    (with-signal vscroll :value-changed
      (redraw canvas))

    (grid-attach sbox 0 0)
    (grid-attach close 1 0)

    (grid-row-configure top-win 0 :weight 1 :min-size 30)
    (grid-row-configure top-win 1 :weight 0 :min-size 30)

    (show top-win)

    (with-signal close :clicked
      (close-window top-win))))
