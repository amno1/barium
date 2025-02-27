;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

;; Standalone example to write a PNG file
(defun cairo-test-png ()
  (let* ((surface (cairo:image-surface-create :argb32 120 120))
         (cr (cairo:context-create surface)))

    ;; Example is in 1.0 x 1.0 coordinate space
    (cairo:scale cr 120.0 120.0)

    ;; Drawing code
    (cairo:set-source-rgb cr 0.0 0.0 0.0)
    (cairo:move-to cr 0.0 0.0)
    (cairo:line-to cr 1.0 1.0)
    (cairo:move-to cr 1.0 0.0)
    (cairo:line-to cr 0.0 1.0)
    (cairo:set-line-width cr 0.2)
    (cairo:stroke-path cr)

    (cairo:rectangle cr 0.0 0.0 0.5 0.5)
    (cairo:set-source-rgba cr 1.0 0.0 0.0 0.8)
    (cairo:fill-path cr)

    (cairo:rectangle cr 0.0 0.5 0.5 0.5)
    (cairo:set-source-rgba cr 0.0 1.0 0.0 0.6)
    (cairo:fill-path cr)

    (cairo:rectangle cr 0.5 0.0 0.5 0.5)
    (cairo:set-source-rgba cr 0.0 0.0 1.0 0.4)
    (cairo:fill-path cr)

    ;; Write output and clean up
    (cairo:surface-write-to-png surface "test-cairo.png")
    (cairo:context-destroy cr)
    (cairo:surface-destroy surface)))


(define-barium-test test-cairo ()
  (with-objects ()
      ((win window :width 400 :height 430 :title "cairo | Barium test")
       (canvas canvas :parent win :x 0 :y 0 :width 400 :height 400
                      :buffered t) ;; for code coverage
       (button button :parent win :x 0 :y 400 :text "Draw!")
       (close button :parent win :x 200 :y 400 :text "Close"))

    (flet
        ((update ()
           (with-cairo (cr canvas)

             ;; Example is in 1.0 x 1.0 coordinate space
             (cairo:scale cr (get-width canvas) (get-height canvas))

             ;; Drawing code - first clear the drawing area
             (cairo:set-source-rgb cr 1.0 1.0 1.0)
             (cairo:paint cr)

             ;; Some straight lines
             (cairo:set-source-rgb cr 0.0 0.0 0.0)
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

             ;; Text
             (cairo:set-source-rgb cr 0.5 1.0 0.5)
             (cairo:select-font-face cr "Georgia" :normal :normal)
             (cairo:set-font-size cr 0.05)
             (let* ((txt "Árvíztűrő tükörfúrógép")
                    (ext (cairo:text-extents cr txt)))
               (cairo:with-text-extents ((xbr ybr width height) ext)
                 (cairo:move-to cr
                                (- 0.5 (/ width 2) xbr)
                                (- 0.45 (/ height 2) ybr))
                 (cairo:show-text cr txt)))

             ;; Dashed line
             (cairo:move-to cr 0.0 0.3)
             (cairo:line-to cr 1.0 0.3)
             (cairo:set-dash cr (list 0.01 0.05 0.02 0.03))
             (cairo:set-line-width cr 0.01)
             (cairo:set-source-rgb cr 1.0 1.0 0.5)
             (cairo:stroke-path cr)

             ;; Gradient pattern
             (cairo:with-pattern-radial (pat 0.8 0.2 0.03 0.7 0.3 0.3)
               (cairo:pattern-add-color-stop-rgba pat 0 1 1 0.7 1)
               (cairo:pattern-add-color-stop-rgba pat 1 1 1 0.7 0)
               (cairo:set-source cr pat)
               (cairo:arc cr 0.8 0.2 0.5 0 (* 2 pi))
               (cairo:fill-path cr))

             ;; Rotated text
             (cairo:set-source-rgb cr 0.7 0.7 0.3)
             (cairo:select-font-face cr "Arial" :normal :normal)
             (cairo:set-font-size cr 0.045)
             (cairo:move-to cr 0.55 0.55)
             (cairo:rotate cr (/ pi 4))
             (cairo:show-text cr "Háztűznéző-füstszívó körút"))))

      (with-signal canvas :draw
        (update))

      (with-signal button :clicked
        (update)))

    (grid-pack win :columns 2 (canvas :colspan 2) button close)
    (grid-col-configure-all win :weight 1 :min-size 100)
    (grid-row-configure win 1 :weight 1 :min-size 30)
    (grid-row-configure win 2 :weight 0 :min-size 30)

    (show win)

    (with-signal close :clicked
      (close-window win))))

(define-barium-test test-cairo-image ()
  (with-objects
      ((path (test-image-path "Image1")))
      ((win window :title "cairo-image | Barium test")
       (canvas canvas :parent win :width 300 :height 300)
       (button button :parent win :text "Swap!")
       (close button :parent win :text "Close")
       (image image :source path))

    (with-signal canvas :draw
      (with-cairo (cr canvas)
        (let ((w (get-width image))
              (h (get-height image)))
          (cairo:scale cr (/ (get-width canvas) w) (/ (get-height canvas) h))
          (cairo:set-source-surface cr (get-surface image) 0 0)
          (cairo:paint cr))))

    (with-signal button :clicked
      (let* ((old-name (pathname-name path))
             (new-name (if (string= old-name "Image1") "Image2" "Image1"))
             (new-path (make-pathname :name new-name :defaults path)))
        (setf path new-path)
        (set-source image path)
        (format t "~&New image: ~Ax~A source: ~A~%"
                (get-width image) (get-height image) (get-source image))
        (redraw canvas)))

    (grid-pack win :columns 2 (canvas :colspan 2) button close)
    (grid-col-configure-all win :weight 1 :min-size 100)
    (grid-row-configure win 1 :weight 1 :min-size 30)
    (grid-row-configure win 2 :weight 0 :min-size 30)

    (show win)

    (with-signal close :clicked
      (close-window win))))
