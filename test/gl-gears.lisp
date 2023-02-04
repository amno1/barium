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

(define-barium-test test-gl-gears
  (let* ((top-win (make-instance 'top-window :title "Barium test"))
         (visual-attrs '(:x-renderable t
                         :drawable-type :window-bit
                         :render-type :rgba-bit
                         :x-visual-type :true-color
                         :double-buffer t
                         :red-size 8
                         :green-size 8
                         :blue-size 8
                         :depth-size 24))
         ;; N.B.: specify visual-attrs to secure a depth buffer
         ;; needed for depth testing to work
         (gl-area (make-instance 'gl-area :parent top-win
                                          :visual-attrs visual-attrs))
         (xp (make-instance 'button :parent top-win :text "X+"))
         (xn (make-instance 'button :parent top-win :text "X-"))
         (yp (make-instance 'button :parent top-win :text "Y+"))
         (yn (make-instance 'button :parent top-win :text "Y-"))
         (zp (make-instance 'button :parent top-win :text "Z+"))
         (zn (make-instance 'button :parent top-win :text "Z-"))
         (step (make-instance 'button :parent top-win :text "Step"))
         (close (make-instance 'button :parent top-win :text "Close"))

         (view-rotx 20.0)
         (view-roty 30.0)
         (view-rotz 0.0)
         gear1 gear2 gear3
         (angle 0.0))

    (grid-attach gl-area 0 0 :colspan 6)
    (grid-attach xp 1 0)
    (grid-attach xn 1 1)
    (grid-attach yp 1 2)
    (grid-attach yn 1 3)
    (grid-attach zp 1 4)
    (grid-attach zn 1 5)
    (grid-attach step 2 0 :colspan 3)
    (grid-attach close 2 3 :colspan 3)

    (loop for i below 6 do
      (grid-col-configure top-win i :weight 1 :min-size (/ 300 6)))
    (grid-row-configure top-win 0 :weight 1 :min-size 300)

    (bnd gl-area :resize
      (gl-make-current gl-area)
      (destructuring-bind (width height) params
        (format t "gl resize: ~Ax~A~%" width height)
        (gl:viewport 0 0 width height)
        (gl:matrix-mode :projection)
        (gl:load-identity)
        (let ((h (/ height width)))
          (gl:frustum -1 1 (- h) h 5 60))
        (gl:matrix-mode :modelview)
        (gl:load-identity)
        (gl:translate 0 0 -40)))

    (bnd gl-area :draw
      (gl-make-current gl-area)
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
          (gl:call-list gear3)))
      (gl-swap-buffers gl-area))

    (bnd gl-area :map-notify
      (gl-make-current gl-area)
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
      (gl:enable :normalize))

    (bnd close :clicked
      (on-close top-win))

    (bnd xp :clicked
      (incf view-rotx 5.0)
      (ba::queue-redraw gl-area))
    (bnd xn :clicked
      (decf view-rotx 5.0)
      (ba::queue-redraw gl-area))
    (bnd yp :clicked
      (incf view-roty 5.0)
      (ba::queue-redraw gl-area))
    (bnd yn :clicked
      (decf view-roty 5.0)
      (ba::queue-redraw gl-area))
    (bnd zp :clicked
      (incf view-rotz 5.0)
      (ba::queue-redraw gl-area))
    (bnd zn :clicked
      (decf view-rotz 5.0)
      (ba::queue-redraw gl-area))
    (bnd step :clicked
      (incf angle 2.0)
      (ba::queue-redraw gl-area))

    (push #'(lambda ()
              (incf angle 2.0)
              (ba::queue-redraw gl-area))
          ba::*idle-funs*)

    (show top-win)))
