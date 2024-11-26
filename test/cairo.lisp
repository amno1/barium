(in-package #:barium-test)

;; Standalone example to write a PNG file
(defun cairo-test-png ()
  (let* ((surface (cairo:image-surface-create :argb32 120 120))
         (cr (cairo:context-create surface)))

    ;; Example is in 1.0 x 1.0 coordinate space
    (cairo:scale cr 120.0d0 120.0d0)

    ;; Drawing code
    (cairo:set-source-rgb cr 0.0d0 0.0d0 0.0d0)
    (cairo:move-to cr 0.0d0 0.0d0)
    (cairo:line-to cr 1.0d0 1.0d0)
    (cairo:move-to cr 1.0d0 0.0d0)
    (cairo:line-to cr 0.0d0 1.0d0)
    (cairo:set-line-width cr 0.2d0)
    (cairo:stroke-path cr)

    (cairo:rectangle cr 0.0d0 0.0d0 0.5d0 0.5d0)
    (cairo:set-source-rgba cr 1.0d0 0.0d0 0.0d0 0.8d0)
    (cairo:fill-path cr)

    (cairo:rectangle cr 0.0d0 0.5d0 0.5d0 0.5d0)
    (cairo:set-source-rgba cr 0.0d0 1.0d0 0.0d0 0.6d0)
    (cairo:fill-path cr)

    (cairo:rectangle cr 0.5d0 0.0d0 0.5d0 0.5d0)
    (cairo:set-source-rgba cr 0.0d0 0.0d0 1.0d0 0.4d0)
    (cairo:fill-path cr)

    ;; Write output and clean up
    (cairo:surface-write-to-png surface "test-cairo.png")
    (cairo:context-destroy cr)
    (cairo:surface-destroy surface)))


(define-barium-test test-cairo ()
  (let* ((top-win (make-instance 'top-window :width 400 :height 430
                                             :title "Barium test"))
         (canvas (make-instance 'canvas :parent top-win :x 0 :y 0
                                        :width 400 :height 400))
         (button (make-instance 'button :parent top-win :x 0 :y 400
                                        :text "Draw!"))
         (close (make-instance 'button :parent top-win :x 200 :y 400
                                       :text "Close")))

    (flet
        ((update ()
           (with-cairo (cr canvas)

             ;; Example is in 1.0 x 1.0 coordinate space
             (cairo:scale cr
                          (coerce (get-width canvas) 'double-float)
                          (coerce (get-height canvas) 'double-float))

             ;; Drawing code - first clear the drawing area
             (cairo:set-source-rgb cr 1.0d0 1.0d0 1.0d0)
             (cairo:rectangle cr 0.0d0 0.0d0 1.0d0 1.0d0)
             (cairo:fill-path cr)

             ;; Some straight lines
             (cairo:set-source-rgb cr 0.0d0 0.0d0 0.0d0)
             (cairo:move-to cr 0.0d0 0.0d0)
             (cairo:line-to cr 1.0d0 1.0d0)
             (cairo:move-to cr 1.0d0 0.0d0)
             (cairo:line-to cr 0.0d0 1.0d0)
             (cairo:set-line-width cr 0.2d0)
             (cairo:stroke-path cr)

             ;; Some (translucent) rectangles
             (cairo:rectangle cr 0.0d0 0.0d0 0.5d0 0.5d0)
             (cairo:set-source-rgba cr 1.0d0 0.0d0 0.0d0 0.8d0)
             (cairo:fill-path cr)

             (cairo:rectangle cr 0.0d0 0.5d0 0.5d0 0.5d0)
             (cairo:set-source-rgba cr 0.0d0 1.0d0 0.0d0 0.6d0)
             (cairo:fill-path cr)

             (cairo:rectangle cr 0.5d0 0.0d0 0.5d0 0.5d0)
             (cairo:set-source-rgba cr 0.0d0 0.0d0 1.0d0 0.4d0)
             (cairo:fill-path cr)

             ;; Text
             (cairo:set-source-rgb cr 0.5d0 0.5d0 0.5d0)
             (cairo:select-font-face cr "Georgia" :normal :normal)
             (cairo:set-font-size cr 0.05d0)
             (let* ((txt "Árvíztűrő tükörfúrógép")
                    (ext (cairo:text-extents cr txt)))
               (cairo:with-text-extents ((xbr ybr width height) ext)
                 (cairo:move-to cr
                                (- 0.5d0 (/ width 2) xbr)
                                (- 0.5d0 (/ height 2) ybr))
                 (cairo:show-text cr txt)))

             ;; Dashed line
             (cairo:move-to cr 0.0d0 0.3d0)
             (cairo:line-to cr 1.0d0 0.3d0)
             (cairo:set-dash cr (list 0.01 0.05 0.02 0.03))
             (cairo:set-line-width cr 0.01d0)
             (cairo:set-source-rgb cr 1.0d0 1.0d0 0.5d0)
             (cairo:stroke-path cr))))

      (with-event (canvas exposure-event ())
        (update))

      (with-signal button :clicked
        (update)))

    (grid-attach canvas 0 0 :colspan 2)
    (grid-attach button 1 0)
    (grid-attach close 1 1)

    (grid-col-configure top-win 0 :weight 1 :min-size 100)
    (grid-col-configure top-win 1 :weight 1 :min-size 100)
    (grid-row-configure top-win 0 :weight 1 :min-size 30)
    (grid-row-configure top-win 1 :weight 0 :min-size 30)

    (show top-win)

    (with-signal close :clicked
      (close-window top-win))))
