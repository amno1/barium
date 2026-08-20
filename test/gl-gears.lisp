;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

;; Adapted from the cl-opengl gears demo (lispier version)

(in-package #:barium-test)

(defconstant +pif+ (coerce pi 'single-float))

(defun draw-gear (inner-radius outer-radius width n-teeth tooth-depth)
  "Draw a gear."
  (declare (single-float inner-radius outer-radius width tooth-depth)
           (fixnum n-teeth))
  (let ((r0 inner-radius)
        (r1 (- outer-radius (/ tooth-depth 2.0)))
        (r2 (+ outer-radius (/ tooth-depth 2.0)))
        (da (/ (* 2.0 +pif+) n-teeth 4.0)))
    (gl:shade-model :flat)
    (gl:normal 0 0 1)
    ;; Draw front face.
    (gl:with-primitives :quad-strip
      (dotimes (i (1+ n-teeth))
        (let ((angle (/ (* i 2.0 +pif+) n-teeth)))
          (gl:vertex (* r0 (cos angle)) (* r0 (sin angle)) (* width 0.5))
          (gl:vertex (* r1 (cos angle)) (* r1 (sin angle)) (* width 0.5))
          (gl:vertex (* r0 (cos angle)) (* r0 (sin angle)) (* width 0.5))
          (gl:vertex (* r1 (cos (+ angle (* 3 da))))
                     (* r1 (sin (+ angle (* 3 da))))
                     (* width 0.5)))))
    ;; Draw front sides of teeth.
    (gl:with-primitives :quads
      (dotimes (i n-teeth)
        (let ((angle (/ (* i 2.0 +pif+) n-teeth)))
          (gl:vertex (* r1 (cos angle)) (* r1 (sin angle)) (* width 0.5))
          (gl:vertex (* r2 (cos (+ angle da))) (* r2 (sin (+ angle da)))
                     (* width 0.5))
          (gl:vertex (* r2 (cos (+ angle (* 2 da))))
                     (* r2 (sin (+ angle (* 2 da))))
                     (* width 0.5))
          (gl:vertex (* r1 (cos (+ angle (* 3 da))))
                     (* r1 (sin (+ angle (* 3 da))))
                     (* width 0.5)))))
    (gl:normal 0 0 -1)
    ;; Draw back face.
    (gl:with-primitives :quad-strip
      (dotimes (i (1+ n-teeth))
        (let ((angle (/ (* i 2.0 +pif+) n-teeth)))
          (gl:vertex (* r1 (cos angle)) (* r1 (sin angle)) (* width -0.5))
          (gl:vertex (* r0 (cos angle)) (* r0 (sin angle)) (* width -0.5))
          (gl:vertex (* r1 (cos (+ angle (* 3 da))))
                       (* r1 (sin (+ angle (* 3 da))))
                       (* width -0.5))
          (gl:vertex (* r0 (cos angle)) (* r0 (sin angle)) (* width -0.5)))))
    ;; Draw back sides of teeth.
    (gl:with-primitives :quads
      (dotimes (i n-teeth)
        (let ((angle (/ (* i 2.0 +pif+) n-teeth)))
          (gl:vertex (* r1 (cos (+ angle (* 3 da))))
                     (* r1 (sin (+ angle (* 3 da))))
                     (* (- width) 0.5))
          (gl:vertex (* r2 (cos (+ angle (* 2 da))))
                     (* r2 (sin (+ angle (* 2 da))))
                     (* (- width) 0.5))
          (gl:vertex (* r2 (cos (+ angle da))) (* r2 (sin (+ angle da)))
                     (* (- width) 0.5))
          (gl:vertex (* r1 (cos angle)) (* r1 (sin angle)) (* (- width) 0.5)))))
    ;; Draw outward faces of teeth.
    (gl:with-primitives :quad-strip
      (dotimes (i n-teeth)
        (let ((angle (/ (* i 2.0 +pif+) n-teeth)))
          (gl:vertex (* r1 (cos angle)) (* r1 (sin angle)) (* width 0.5))
          (gl:vertex (* r1 (cos angle)) (* r1 (sin angle)) (* (- width) 0.5))
          (let* ((u (- (* r2 (cos (+ angle da))) (* r1 (cos angle))))
                 (v (- (* r2 (sin (+ angle da))) (* r1 (sin angle))))
                 (len (sqrt (+ (* u u) (* v v)))))
            (setq u (/ u len))
            (setq v (/ u len))
            (gl:normal v (- u) 0.0)
            (gl:vertex (* r2 (cos (+ angle da))) (* r2 (sin (+ angle da)))
                       (* width 0.5))
            (gl:vertex (* r2 (cos (+ angle da))) (* r2 (sin (+ angle da)))
                       (* (- width) 0.5))
            (gl:normal (cos angle) (sin angle) 0.0)
            (gl:vertex (* r2 (cos (+ angle (* 2 da))))
                       (* r2 (sin (+ angle (* 2 da))))
                       (* width 0.5))
            (gl:vertex (* r2 (cos (+ angle (* 2 da))))
                       (* r2 (sin (+ angle (* 2 da))))
                       (* (- width) 0.5))
            (setq u (- (* r1 (cos (+ angle (* 3 da))))
                       (* r2 (cos (+ angle (* 2 da))))))
            (setq v (- (* r1 (sin (+ angle (* 3 da))))
                       (* r2 (sin (+ angle (* 2 da))))))
            (gl:normal v (- u) 0.0)
            (gl:vertex (* r1 (cos (+ angle (* 3 da))))
                       (* r1 (sin (+ angle (* 3 da))))
                       (* width 0.5))
            (gl:vertex (* r1 (cos (+ angle (* 3 da))))
                       (* r1 (sin (+ angle (* 3 da))))
                       (* (- width) 0.5))
            (gl:normal (cos angle) (sin angle) 0.0))))
      (gl:vertex (* r1 (cos 0)) (* r1 (sin 0)) (* width 0.5))
      (gl:vertex (* r1 (cos 0)) (* r1 (sin 0)) (* (- width) 0.5)))
    ;; Draw inside radius cylinder.
    (gl:shade-model :smooth)
    (gl:with-primitives :quad-strip
      (dotimes (i (1+ n-teeth))
        (let ((angle (/ (* i 2.0 +pif+) n-teeth)))
          (gl:normal (- (cos angle)) (- (sin angle)) 0.0)
          (gl:vertex (* r0 (cos angle)) (* r0 (sin angle)) (* (- width) 0.5))
          (gl:vertex (* r0 (cos angle)) (* r0 (sin angle)) (* width 0.5)))))))

(define-barium-test test-gl-gears ()
  (with-objects
      ((view-rotx 20.0)
       (view-roty 30.0)
       (view-rotz 0.0)
       gear1 gear2 gear3
       (angle 0.0)
       orig-rot orig-click)
      ((win window :width 300 :height 370
                   :title "gl-gears | Barium test" :background #x000000)
       (gl-area gl-area :parent win
                        :event-flags '(:button-press-mask
                                       :button1-motion-mask))
       (refresh base:periodic-lambda
                :interval (/ 1 *frames-per-second*)
                :lambda (lambda ()
                          (gl-make-current gl-area)
                          (incf angle (/ 70 *frames-per-second*)) ;; 70 degrees per second
                          (redraw gl-area)
                          nil))
       (xp button :parent win :text "X+")
       (xn button :parent win :text "X-")
       (yp button :parent win :text "Y+")
       (yn button :parent win :text "Y-")
       (zp button :parent win :text "Z+")
       (zn button :parent win :text "Z-")
       (close button :parent win :text "Close"))

    (grid-pack win :columns 6
               (gl-area :colspan 6)
               xp xn yp yn zp zn
               (close :colspan 6))
    (grid-col-configure-all win :weight 1)
    (grid-row-configure win 1 :weight 1 :min-size 50)

    (with-event (gl-area resize-event (width height))
      (gl:viewport 0 0 width height)
      (gl:matrix-mode :projection)
      (gl:load-identity)
      (let ((h (/ height width)))
        (gl:frustum -1 1 (- h) h 5 60))
      (gl:matrix-mode :modelview)
      (gl:load-identity)
      (gl:translate 0 0 -40))

    (with-signal gl-area :draw
      (gl:clear :color-buffer :depth-buffer)
      (gl:with-pushed-matrix
        (gl:rotate view-rotx 1 0 0)
        (gl:rotate view-roty 0 1 0)
        (gl:rotate view-rotz 0 0 1)
        (gl:with-pushed-matrix ; gear1
          (gl:translate -3 -2 0)
          (gl:rotate angle 0 0 1)
          (gl:call-list gear1))
        (gl:with-pushed-matrix ; gear2
          (gl:translate 3.1 -2 0)
          (gl:rotate (- (* -2 angle) 9) 0 0 1)
          (gl:call-list gear2))
        (gl:with-pushed-matrix ; gear3
          (gl:translate -3.1 4.2 0.0)
          (gl:rotate (- (* -2 angle) 25) 0 0 1)
          (gl:call-list gear3))))

    (with-event (gl-area map-notify-event ())
      (gl:light :light0 :position #(5.0 5.0 10.0 0.0))
      (gl:enable :cull-face :lighting :light0 :depth-test)
      ;; gear 1
      (setq gear1 (gl:gen-lists 1))
      (gl:with-new-list (gear1 :compile)
        (gl:material :front :ambient-and-diffuse #(0.8 0.1 0.0 1.0)) ; red
        (draw-gear 1.0 4.0 1.0 20 0.7))
      ;; gear 2
      (setq gear2 (gl:gen-lists 1))
      (gl:with-new-list (gear2 :compile)
        (gl:material :front :ambient-and-diffuse #(0.0 0.8 0.2 1.0)) ; green
        (draw-gear 0.5 2.0 2.0 10 0.7))
      ;; gear 3
      (setq gear3 (gl:gen-lists 1))
      (gl:with-new-list (gear3 :compile)
        (gl:material :front :ambient-and-diffuse #(0.2 0.2 1.0 1.0)) ; blue
        (draw-gear 1.3 2.0 0.5 10 0.7))
      (gl:enable :normalize)

      (add-event-source refresh))

    (with-event (gl-area button-press-event (state button x y))
      (case button
        (1 (setf orig-rot (list view-rotx view-roty)
                 orig-click (list x y)))
        (4 (incf view-rotz 5.0))
        (5 (decf view-rotz 5.0))))

    (with-event (gl-area motion-notify-event (state x y))
      (when (and orig-rot orig-click)
        (setf view-rotx (+ (car orig-rot) (- y (cadr orig-click)))
              view-roty (+ (cadr orig-rot) (- x (car orig-click))))
        (redraw gl-area)))

    (with-event (gl-area destroy-notify-event ())
      (remove-event-source refresh))

    (with-signal close :clicked
      (close-window win))

    (with-signal xp :clicked
      (incf view-rotx 5.0)
      (redraw gl-area))
    (with-signal xn :clicked
      (decf view-rotx 5.0)
      (redraw gl-area))
    (with-signal yp :clicked
      (incf view-roty 5.0)
      (redraw gl-area))
    (with-signal yn :clicked
      (decf view-roty 5.0)
      (redraw gl-area))
    (with-signal zp :clicked
      (incf view-rotz 5.0)
      (redraw gl-area))
    (with-signal zn :clicked
      (decf view-rotz 5.0)
      (redraw gl-area))

    (show win)))
