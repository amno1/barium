;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-event-loop ()
  (with-objects ()
      ((win window :title "event-loop | Barium test")
       (canvas canvas :parent win :border-width 2 :border-color #x000000)
       (panel container :parent win)
       (cb1 checkbutton :parent panel :text "Draw circles every 1/3 seconds")
       (cb2 checkbutton :parent panel :text "Draw boxes every 1/5 seconds")
       (clr-btn button :parent panel :text "Clear canvas after 3 seconds")
       (close button :parent panel :text "Close"))

    (grid-col-configure panel 1 :weight 1 :margin 5)
    (grid-col-configure panel 2 :weight 1 :margin 5)
    (grid-pack panel :columns 2 cb1 clr-btn cb2 close)

    (grid-col-configure win 1 :weight 1 :margin 20)
    (grid-row-configure win 1 :weight 1 :min-size 600)
    (grid-pack win :columns 1 canvas (panel :margin-top 5))

    (labels
        ((draw-circle-fn ()
           (format t "~&~:D: circle~%" (get-internal-real-time))
           (with-cairo (cr canvas)
             (let ((xr (random (get-width canvas)))
                   (yr (random (get-height canvas))))
               (cairo:arc cr xr yr 5 0 (* 2 pi))
               (set-source-rgb cr (random-color))
               (cairo:fill-path cr)))
           nil) ;; keep repeating
         (draw-box-fn ()
           (format t "~&~:D: box~%" (get-internal-real-time))
           (with-cairo (cr canvas)
             (let ((x (random (- (get-width canvas) 8)))
                   (y (random (- (get-height canvas) 8))))
               (cairo:rectangle cr x y 8 8)
               (set-source-rgb cr (random-color))
               (cairo:fill-path cr)))
           nil) ;; keep repeating
         (clear-canvas-fn ()
           (format t "~&~:D: clear canvas~%" (get-internal-real-time))
           (with-cairo (cr canvas)
             (set-source-rgb cr (rgb-adjust-lumi (random-color) 0.4))
             (cairo:paint cr))
           'return-value-discarded))

      (with-objects ()
          ((draw-circle periodic-lambda :interval 1/3 :lambda #'draw-circle-fn)
           (draw-box periodic-lambda :interval 1/5 :lambda #'draw-box-fn)
           (clear-canvas deferred-lambda :interval 3 :lambda #'clear-canvas-fn))
        (with-signal cb1 :toggled
          (if (get-checked cb1)
              (add-event-source draw-circle)
              (remove-event-source draw-circle)))
        (with-signal cb2 :toggled
          (if (get-checked cb2)
              (add-event-source draw-box)
              (remove-event-source draw-box)))
        (with-signal clr-btn :clicked
          (format t "~&~:D: request clear~%" (get-internal-real-time))
          (add-event-source clear-canvas))
        (with-event (canvas destroy-notify-event ())
          (remove-event-source draw-circle)
          (remove-event-source draw-box)
          (remove-event-source clear-canvas)))

      (with-event (canvas resize-event (width height))
        (clear-canvas-fn))

      (with-signal close :clicked
        (close-window win)))

    (show win)))
