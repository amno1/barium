(in-package #:barium-test)

(gl:define-gl-array-format position-color
  (gl:vertex :type :float :components (x y))
  (gl:color :type :unsigned-char :components (r g b)))

(define-barium-test test-gl-array ()
  (let* ((top-win (make-instance 'top-window :title "Barium test"))
         (gl-area (make-instance 'gl-area :parent top-win))
         (close (make-instance 'button :parent top-win :text "Close"))
         (vertex-array (gl:alloc-gl-array '(:struct position-color) 5))
         (indices-array (gl:alloc-gl-array :unsigned-short 10)))

    (grid-attach gl-area 0 0)
    (grid-attach close 1 0)

    (grid-col-configure top-win 0 :weight 1 :min-size 300)
    (grid-row-configure top-win 0 :weight 1 :min-size 300)

    (bnd gl-area :resize
      (let ((width (first params))
            (height (second params)))
        (gl-make-current gl-area)
        (gl:viewport 0 0 width height)))

    (bnd gl-area :draw
      (gl-make-current gl-area)
      (gl:clear-color 0 0 0 0)
      (gl:clear :color-buffer)
      (gl:enable-client-state :vertex-array)
      (gl:enable-client-state :color-array)
      (gl:bind-gl-vertex-array vertex-array)
      (gl:draw-elements :lines indices-array)
      (gl-swap-buffers gl-area))

    (bnd close :clicked (on-close top-win))

    (bnd top-win :close
      (gl-make-current gl-area)
      (gl:free-gl-array vertex-array)
      (gl:free-gl-array indices-array))

    (bnd gl-area :map-notify
      (gl-make-current gl-area)
      (dotimes (i 5)
        (let ((phi (float (+ (/ pi 2) (* (/ i 5) (* 2 pi))) 0.0)))
          ;; vertices
          (setf (gl:glaref vertex-array i 'x) (cos phi))
          (setf (gl:glaref vertex-array i 'y) (sin phi))
          ;; indices
          (setf (gl:glaref indices-array (* 2 i)) i)
          (setf (gl:glaref indices-array (1+ (* 2 i))) (mod (+ i 2) 5))
          ;; colors
          (setf (gl:glaref vertex-array i 'r) 255)
          (setf (gl:glaref vertex-array i 'g) 0)
          (setf (gl:glaref vertex-array i 'b) 0))))

    (show top-win)))
