(in-package #:barium-test)

(define-barium-test test-gl ()
  (let* ((top-win (make-instance 'top-window :title "Barium test"))
         (gl-area (make-instance 'gl-area :parent top-win))
         (close (make-instance 'button :parent top-win :text "Close")))

    (grid-attach gl-area 0 0)
    (grid-attach close 1 0)

    (grid-col-configure top-win 0 :weight 1 :min-size 300)
    (grid-row-configure top-win 0 :weight 1 :min-size 300)

    (with-event (gl-area map-notify-event ())
      (gl-make-current gl-area)
      (flet ((get* (x &optional (j 0 jp))
               (multiple-value-bind (r e) (ignore-errors (if jp
                                                             (gl:get* x j)
                                                             (gl:get* x)))
                 (or e r))))
        (format t "GL version: ~a~%" (get* :version))
        (format t "GLSL version: ~a~%" (get* :shading-language-version))
        (format t "GL vendor: ~a~%" (get* :vendor))
        (format t "GL renderer: ~a~%" (get* :renderer))))

    (with-event (gl-area resize-event (width height))
      (format t "gl resize: ~Ax~A~%" width height)
      (gl-make-current gl-area)
      (gl:viewport 0 0 width height))

    (with-signal gl-area :draw
      (gl-make-current gl-area)
      (gl:clear-color 0.3 0.3 1.0 0)
      (gl:clear :color-buffer)
      (gl-swap-buffers gl-area))

    (with-signal close :clicked
      (close-window top-win))

    (show top-win)))

(define-barium-test test-gl-2 ()
  (let* ((tw1 (make-instance 'top-window :title "Barium test"
                                         :x :random :y :random))
         (gl1 (make-instance 'gl-area :parent tw1))
         (cl1 (make-instance 'button :parent tw1 :text "Close"))
         (tw2 (make-instance 'top-window :title "Barium test"
                                         :x :random :y :random))
         (gl2 (make-instance 'gl-area :parent tw2))
         (cl2 (make-instance 'button :parent tw2 :text "Close"))
         (tw3 (make-instance 'top-window :title "Barium test"
                                         :x :random :y :random))
         (label (make-instance 'label :parent tw3 :text "Non-GL window"
                                      :x-align :center :y-align :center))
         (cl3 (make-instance 'button :parent tw3 :text "Close")))

    (grid-attach gl1 0 0)
    (grid-attach cl1 1 0)
    (grid-col-configure tw1 0 :weight 1 :min-size 300)
    (grid-row-configure tw1 0 :weight 1 :min-size 300)

    (grid-attach gl2 0 0)
    (grid-attach cl2 1 0)
    (grid-col-configure tw2 0 :weight 1 :min-size 300)
    (grid-row-configure tw2 0 :weight 1 :min-size 300)

    (grid-attach label 0 0)
    (grid-attach cl3 1 0)
    (grid-col-configure tw3 0 :weight 1 :min-size 500)
    (grid-row-configure tw3 0 :weight 1 :min-size 200)
    (grid-attach label 0 0)

    (with-event (gl1 map-notify-event ())
      (gl-make-current gl1)
      (flet ((get* (x &optional (j 0 jp))
               (multiple-value-bind (r e) (ignore-errors (if jp
                                                             (gl:get* x j)
                                                             (gl:get* x)))
                 (or e r))))
        (format t "GL version: ~a~%" (get* :version))
        (format t "GLSL version: ~a~%" (get* :shading-language-version))
        (format t "GL vendor: ~a~%" (get* :vendor))
        (format t "GL renderer: ~a~%" (get* :renderer))))

    (with-event (gl1 resize-event (width height))
      (format t "gl1 resize: ~Ax~A~%" width height))

    (with-signal gl1 :draw
      (gl-make-current gl1)
      (gl:clear-color 0.3 0.3 1.0 0)
      (gl:clear :color-buffer)
      (gl-swap-buffers gl1))

    (with-signal cl1 :clicked
      (close-window tw1))

    (with-event (gl2 resize-event (width height))
      (format t "gl2 resize: ~Ax~A~%" width height))

    (with-signal gl2 :draw
      (gl-make-current gl2)
      (gl:clear-color 1.0 0.3 0.3 0)
      (gl:clear :color-buffer)
      (gl-swap-buffers gl2))

    (with-signal cl2 :clicked
      (close-window tw2))

    (with-signal cl3 :clicked
      (close-window tw3))

    (show tw1)
    (show tw2)
    (show tw3)))
