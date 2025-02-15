;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(gl:define-gl-array-format position-color
  (gl:vertex :type :float :components (x y))
  (gl:color :type :unsigned-char :components (r g b)))

(defparameter *max-edges* 100)

(define-barium-test test-gl-array ()
  (let* ((edges 5)
         (top-win (make-instance 'top-window :title "Barium test"))
         (gl-area (make-instance 'gl-area :parent top-win))
         (less (make-instance 'button :parent top-win :text "Less"))
         (count (make-instance 'label :parent top-win :padding 1
                                      :x-align :center
                                      :background #xffffff))
         (more (make-instance 'button :parent top-win :text "More"))
         (close (make-instance 'button :parent top-win :text "Close"))
         (vertex-array (gl:alloc-gl-array '(:struct position-color) *max-edges*))
         (indices-array (gl:alloc-gl-array :unsigned-short (* 2 *max-edges*))))

    (flet
        ((update ()
           (set-text count (format nil "~A edges" edges))
           (gl-make-current gl-area)
           (dotimes (i edges)
             (let ((phi (float (+ (/ pi 2) (* 2 pi i (/ edges))) 0.0)))
               ;; vertices
               (setf (gl:glaref vertex-array i 'x) (cos phi))
               (setf (gl:glaref vertex-array i 'y) (sin phi))
               ;; indices
               (setf (gl:glaref indices-array (* 2 i)) i)
               (setf (gl:glaref indices-array (1+ (* 2 i))) (mod (+ i 2) edges))
               ;; colors
               (setf (gl:glaref vertex-array i 'r) 255)
               (setf (gl:glaref vertex-array i 'g) 0)
               (setf (gl:glaref vertex-array i 'b) 0)))
           (redraw gl-area)))

      (with-signal less :clicked
        (when (> edges 3)
          (decf edges)
          (update)))

      (with-signal more :clicked
        (when (< edges *max-edges*)
          (incf edges)
          (update)))

      (with-event (gl-area exposure-event ())
        (update))
      (with-event (gl-area map-notify-event ())
        (update)))

    (grid-attach gl-area 0 0 :colspan 3)
    (grid-attach less 1 0)
    (grid-attach count 1 1)
    (grid-attach more 1 2)
    (grid-attach close 2 0 :colspan 3)

    (grid-col-configure top-win 0 :weight 0 :min-size 100)
    (grid-col-configure top-win 1 :weight 1 :min-size 100)
    (grid-col-configure top-win 2 :weight 0 :min-size 100)
    (grid-row-configure top-win 0 :weight 1 :min-size 300)

    (with-event (gl-area resize-event (width height))
      (gl:viewport 0 0 width height))

    (with-signal gl-area :draw
      (gl:clear-color 0 0 0 0)
      (gl:clear :color-buffer)
      (gl:enable-client-state :vertex-array)
      (gl:enable-client-state :color-array)
      (gl:bind-gl-vertex-array vertex-array)
      (gl:draw-elements :lines indices-array :count (* 2 edges)))

    (with-signal close :clicked
      (close-window top-win))

    (with-event (top-win close-event ())
      (gl-make-current gl-area)
      (gl:free-gl-array vertex-array)
      (gl:free-gl-array indices-array))

    (show top-win)))
