(defpackage :barium-test
  (:use #:cl #:xlib #:barium)
  (:nicknames #:ba-test)
  (:export
   #:test-menu
   #:test-top-window #:test-top-window-2
   #:test-grid #:test-grid-2 #:test-grid-3
   #:test-fonts
   #:test-gl #:test-gl-2 #:test-gl-array))

(in-package #:barium-test)

(setf *print-circle* t)

(defun trace-evt (win evt params cb-data)
  (declare (ignore cb-data))
  (format t "~&evt on ~A:~%   ~A ~A~%" win evt params))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *menu*
    '(("Top-level window" . #'test-top-window-body)
      ("Multiple windows" . #'test-top-window-2-body)
      ("Grid 1" . #'test-grid-body)
      ("Grid 2" . #'test-grid-2-body)
      ("Grid 3" . #'test-grid-3-body)
      ("Fonts" . #'test-fonts-body)
      ("OpenGL area" . #'test-gl-body)
      ("OpenGL 2 areas" . #'test-gl-2-body)
      ("OpenGL array" . #'test-gl-array-body))))

(defun test-menu ()
  (sb-profile:unprofile)
  (sb-profile:profile
   xlib:open-font xlib:create-gcontext xlib:draw-rectangle xlib:draw-lines
   xlib:draw-glyphs
   ba::process-events ba::bind ba::unbind ba::emit
   ba::layout ba::on-resize ba::draw ba::get-widget ba::set-geometry
   ba::on-configure-notify ba::on-map-notify ba::on-unmap-notify ba::on-exposure
   ba::on-enter-notify ba::on-leave-notify ba::on-focus-in ba::on-focus-out
   ba::on-button-press ba::on-button-release ba::on-key-press ba::on-key-release)

  (with-barium ()
    (let* ((top-win (make-instance 'top-window :title "Barium test"))
           (close (make-instance 'button :parent top-win :text "Close")))
      (macrolet
          ((gen-buttons ()
             `(progn
                ,@(loop
                    for (title . fun) in *menu*
                    for n = 0 then (1+ n) collect
                    `(let ((button (make-instance 'button :parent top-win
                                                          :text ,title)))
                       (grid-attach button ,n 0)
                       (grid-row-configure top-win ,n :weight 1)
                       (bind button :clicked
                             #'(lambda (win evt params cb-data)
                                 (declare (ignore win evt params cb-data))
                                 (funcall ,fun))))))))
        (gen-buttons))

      (grid-attach close (length *menu*) 0)
      (grid-row-configure top-win 1 :weight 1)
      (bind close :clicked
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (on-close top-win)))

      (show top-win)
      (event-loop :timeout 0.05)))

  (sb-profile:report)
  (sb-profile:reset))

(defmacro define-barium-test (name &body body)
  (let ((body-name (intern (format nil "~s-BODY" name))))
    `(progn
       (defun ,body-name ()
         (macrolet ((exit-the-loop () nil))
           (let ((*exit-on-close-p* nil))
             ,@body)))
       (defun ,name ()
         (macrolet ((exit-the-loop () `(exit-loop)))
           (with-barium ()
             ,@body
             (event-loop :timeout 0.05)))))))

(defmacro bnd (widget event &body body)
  `(bind ,widget ,event
         #'(lambda (win evt params cb-data)
             (declare (ignorable win evt params cb-data))
             ,@body)))

(define-barium-test test-top-window
  (let* ((top-win (make-instance 'top-window :width 300 :height 300
                                             :title "Barium test"))
         (label (make-instance 'label :parent top-win :x 30 :y 50
                                      :background #xffff80))
         (label2 (make-instance 'label :parent top-win :x 60 :y 100 :width 200
                                       :text "Are we there yet?"))
         (button (make-instance 'button :parent top-win :x 30 :y 150
                                        :text "Click me!")))
    (bind top-win :configure-notify
          #'(lambda (win evt params cb-data)
              (trace-evt win evt params cb-data)
              (destructuring-bind (x y width height) params
                (declare (ignore x y))
                (set-text label (format nil "~Ax~A" width height)))))
    (bind top-win :key-press #'trace-evt)
    (bind top-win :key-release #'trace-evt)
    (bind top-win :button-press #'trace-evt)
    (bind top-win :button-release #'trace-evt)
    (bind top-win :enter-notify #'trace-evt)
    (bind top-win :leave-notify #'trace-evt)
    (bind top-win :focus-in #'trace-evt)
    (bind top-win :focus-out #'trace-evt)
    (bind button :enter-notify #'trace-evt)
    (bind button :leave-notify #'trace-evt)
    (bind button :key-press #'trace-evt)
    (bind button :key-release #'trace-evt)
    (bind button :clicked
          #'(lambda (win evt params cb-data)
              (trace-evt win evt params cb-data)
              (set-text button "Clicked!")
              (set-text label2 "Getting there...")))
    (bind button :button-press
          #'(lambda (win evt params cb-data)
              (trace-evt win evt params cb-data)
              (cond ((= (second params) 2)
                     (set-x label 50)
                     (set-width label2 220))
                    ((= (second params) 3)
                     (on-close top-win)))))
    (bind button :button-release #'trace-evt)
    (format t "Created: ~A~%" top-win)
    (show top-win)))

(define-barium-test test-top-window-2
  (let (tws)
    (labels
        ((destroy-win (tw msg)
           (destroy tw)
           (setf tws (delete tw tws))
           (if (> (length tws) 0)
               (format t "~A - ~A still open~%" msg (length tws))
               (progn
                 (format t "~A - all closed, exiting!~%" msg)
                 (exit-the-loop))))
         (make-win ()
           (let* ((tw (make-instance
                       'top-window
                       :width 360 :height 240 :title "Barium test"
                       :x :random :y :random :background :random
                       ;; Note: override window close policy for manual handling
                       :exit-on-close-p nil      ; N.B.: default is t
                       :destroy-on-close-p nil)) ; N.B.: default is t
                  (l1 (make-instance 'label :parent tw :x 30 :y 50 :width 300
                                            :text "I haven't made any, yet..."
                                            :background #xffff80))
                  (b1 (make-instance 'button :parent tw :x 30 :y 100
                                             :text "Make one!"))
                  (cl (make-instance 'button :parent tw :x 30 :y 150
                                             :text "Close me!")))
             (bnd tw :close
               (destroy-win tw "Window closed"))
             (bnd tw :button-release
               (destroy-win tw "Window clicked"))
             (bnd b1 :clicked
               (set-text b1 "Make another!")
               (set-text l1 (format nil "I made one at ~A!"
                                    (get-universal-time)))
               (make-win))
             (bnd cl :clicked
               (destroy-win tw "Close button clicked"))

             (push tw tws)
             (format t "Open windows: ~A~%" (length tws))
             (show tw))))

      (make-win))))

(define-barium-test test-grid
  (let* ((top-win (make-instance 'top-window :title "Barium test"))
         (label (make-instance 'label :parent top-win
                                      :text "Do you like ice-cream?"))
         (yes-but (make-instance 'button :parent top-win :text "Yes"))
         (no-but (make-instance 'button :parent top-win :text "No")))

    (grid-attach label 0 0 :colspan 2 :sticky "nsew")
    (grid-attach yes-but 1 0)
    (grid-attach no-but 1 1)

    (grid-col-configure top-win 0 :weight 0.5)
    (grid-col-configure top-win 1 :weight 1)
    (grid-row-configure top-win 0 :weight 1)

    (bnd no-but :clicked
      (set-text label "Oh come on !!!"))
    (bnd yes-but :clicked
      (on-close top-win))

    (show top-win)))

(define-barium-test test-grid-2
  (let* ((top-win (make-instance 'top-window :title "Barium test"))
         (frame (make-instance 'label :parent top-win :text "Frame"))
         (name-label (make-instance 'label :parent top-win :text "Name"))
         (name (make-instance 'label :parent top-win :text "Text entry"))
         (cb-1 (make-instance 'button :parent top-win :text "Resize"
                                      :background #xffff44))
         (cb-2 (make-instance 'button :parent top-win :text "Move"
                                      :background #xff8844))
         (cb-3 (make-instance 'button :parent top-win :text "NOP"))
         (ok (make-instance 'button :parent top-win :text "OK"))
         (cancel (make-instance 'button :parent top-win :text "Cancel")))

    (grid-attach frame 0 0 :colspan 3 :rowspan 2 :sticky "nsew")
    (grid-attach name-label 0 3 :colspan 2 :sticky "nw" :pad-x 0)
    (grid-attach name 1 3 :colspan 2 :sticky "nsew" :pad-y 0 :pad-x 0)
    (grid-attach cb-1 2 0)
    (grid-attach cb-2 2 1)
    (grid-attach cb-3 2 2)
    (grid-attach ok 2 3)
    (grid-attach cancel 2 4)

    (grid-col-configure top-win 0 :weight 3)
    (grid-col-configure top-win 1 :weight 3)
    (grid-col-configure top-win 2 :weight 3)
    (grid-col-configure top-win 3 :weight 1)
    (grid-col-configure top-win 4 :weight 1)
    (grid-row-configure top-win 1 :weight 1)

    (bind top-win :configure-notify #'trace-evt)
    (bind top-win :map-notify #'trace-evt)
    (bind top-win :unmap-notify #'trace-evt)
    (bind cancel :configure-notify #'trace-evt)

    (bnd cb-1 :clicked
      (resize top-win 300 150))
    (bnd cb-2 :clicked
      (move top-win 200 100))
    (bnd ok :clicked
      (on-close top-win))

    (show top-win)))

(define-barium-test test-grid-3
  (let* ((top-win (make-instance 'top-window :title "Barium test"))
         (left (make-instance 'button :parent top-win :text "Left"
                                      :background #x88ff66))
         (right (make-instance 'button :parent top-win :text "Right"
                                       :background #x88ff66))
         (up (make-instance 'button :parent top-win :text "Up"
                                    :background #x88ff66))
         (down (make-instance 'button :parent top-win :text "Down"
                                      :background #x88ff66))
         (taller (make-instance 'button :parent top-win :text "Taller"
                                        :background #xffff66))
         (shorter (make-instance 'button :parent top-win :text "Shorter"
                                         :background #xffff66))
         (slimmer (make-instance 'button :parent top-win :text "Slimmer"
                                         :background #xffff66))
         (fatter (make-instance 'button :parent top-win :text "Fatter"
                                        :background #xffff66))
         (close (make-instance 'button :parent top-win :text "Close"
                                       :background #xffaa88)))

    (grid-attach up 1 2 :colspan 3)
    (grid-attach left 2 1 :rowspan 3)
    (grid-attach right 2 5 :rowspan 3)
    (grid-attach down 5 2 :colspan 3)
    (grid-attach taller 2 3)
    (grid-attach slimmer 3 2)
    (grid-attach close 3 3)
    (grid-attach fatter 3 4)
    (grid-attach shorter 4 3)

    (grid-col-configure top-win 3 :weight 1)
    (grid-row-configure top-win 3 :weight 1)

    (bnd left :clicked
      (move top-win -10 0 :relative))
    (bnd right :clicked
      (move top-win 10 0 :relative))
    (bnd up :clicked
      (move top-win 0 -10 :relative))
    (bnd down :clicked
      (move top-win 0 10 :relative))
    (bnd taller :clicked
      (resize top-win 0 10 :relative))
    (bnd fatter :clicked
      (resize top-win 10 0 :relative))
    (bnd slimmer :clicked
      (resize top-win -10 0 :relative))
    (bnd shorter :clicked
      (resize top-win 0 -10 :relative))
    (bnd close :clicked
      (on-close top-win))

    (show top-win)))

(define-barium-test test-fonts
  (let* ((pattern "-misc-fixed-medium-*-iso10646-1")
         (fnames (xlib:list-font-names (ba::context-dpy ba::*context*) pattern))
         (page-size 25)
         (page 0)
         nrs
         labels
         (top-win (make-instance 'top-window :title "Barium test"))
         (caption (make-instance 'label :parent top-win))
         (prev (make-instance 'button :parent top-win :text "Prev"))
         (next (make-instance 'button :parent top-win :text "Next"))
         (close (make-instance 'button :parent top-win :text "Close")))

    (flet
        ((update-page ()
           (loop for ix from 0 below page-size do
             (let* ((font-ix (+ (* page page-size) ix))
                    (font (nth font-ix fnames)))
               (set-text caption
                         (format nil "Fonts matching ~S: Total ~A  Page ~A/~A"
                                 pattern
                                 (length fnames)
                                 (1+ page)
                                 (ceiling (/ (length fnames) page-size))))
               (if font
                   (progn
                     (set-text (nth ix nrs) (format nil "~A" font-ix))
                     (set-font (nth ix labels) font)
                     (set-text (nth ix labels) font))
                   (progn
                     (set-text (nth ix nrs) " ")
                     (set-text (nth ix labels) " ")))))))

      ;;(format t "~A~%" fnames)

      (grid-attach caption 0 0 :colspan 4)
      (grid-attach prev 1 0 :colspan 2)
      (grid-attach next 1 2)
      (grid-attach close 1 3)

      (grid-col-configure top-win 1 :weight 1)
      (grid-col-configure top-win 2 :weight 1)
      (grid-col-configure top-win 3 :weight 1)

      (loop for ix from 0 below page-size do
        (let ((nr (make-instance 'label :parent top-win :text " "))
              (label (make-instance 'label :parent top-win))
              (row (+ ix 2)))
          (setf nrs (append nrs (list nr)))
          (setf labels (append labels (list label)))
          (grid-attach nr row 0)
          (grid-attach label row 1 :colspan 3)
          (grid-row-configure top-win row :weight 1)))

      (update-page)

      (bnd prev :clicked
        (when (> page 0)
          (decf page)
          (update-page)))

      (bnd next :clicked
        (when (< page (1- (ceiling (/ (length fnames) page-size))))
          (incf page)
          (update-page)))

      (bnd close :clicked
        (on-close top-win)))

    (show top-win)))

(define-barium-test test-gl
  (let* ((top-win (make-instance 'top-window :title "Barium test"))
         (gl-area (make-instance 'gl-area :parent top-win))
         (close (make-instance 'button :parent top-win :text "Close")))

    (grid-attach gl-area 0 0)
    (grid-attach close 1 0)

    (grid-col-configure top-win 0 :weight 1 :min-size 300)
    (grid-row-configure top-win 0 :weight 1 :min-size 300)

    (bnd gl-area :resize
      (format t "gl resize: ~Ax~A~%" (first params) (second params)))

    (bnd gl-area :draw
      (gl-make-current gl-area)
      (gl:clear-color 0.3 0.3 1.0 0)
      (gl:clear :color-buffer)
      (gl-swap-buffers gl-area))

    (bnd close :clicked
      (on-close top-win))

    (flet ((get* (x &optional (j 0 jp))
             (multiple-value-bind (r e) (ignore-errors (if jp
                                                           (gl:get* x j)
                                                           (gl:get* x)))
               (or e r))))
      (format t "GL version: ~a~%" (get* :version))
      (format t "GLSL version: ~a~%" (get* :shading-language-version))
      (format t "GL vendor: ~a~%" (get* :vendor))
      (format t "GL renderer: ~a~%" (get* :renderer)))

    (show top-win)))

(define-barium-test test-gl-2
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
         (label (make-instance 'label :parent tw3 :text "Non-GL window"))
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

    (bnd gl1 :resize
      (format t "gl1 resize: ~Ax~A~%" (first params) (second params)))

    (bnd gl1 :draw
      (gl-make-current gl1)
      (gl:clear-color 0.3 0.3 1.0 0)
      (gl:clear :color-buffer)
      (gl-swap-buffers gl1))

    (bnd cl1 :clicked
      (on-close tw1))

    (bnd gl2 :resize
      (format t "gl2 resize: ~Ax~A~%" (first params) (second params)))

    (bnd gl2 :draw
      (gl-make-current gl2)
      (gl:clear-color 1.0 0.3 0.3 0)
      (gl:clear :color-buffer)
      (gl-swap-buffers gl2))

    (bnd cl2 :clicked
      (on-close tw2))

    (bnd cl3 :clicked
      (on-close tw3))

    (flet ((get* (x &optional (j 0 jp))
             (multiple-value-bind (r e) (ignore-errors (if jp
                                                           (gl:get* x j)
                                                           (gl:get* x)))
               (or e r))))
      (format t "GL version: ~a~%" (get* :version))
      (format t "GLSL version: ~a~%" (get* :shading-language-version))
      (format t "GL vendor: ~a~%" (get* :vendor))
      (format t "GL renderer: ~a~%" (get* :renderer)))

    (show tw1)
    (show tw2)
    (show tw3)))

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
        (format t "gl resize: ~Ax~A~%" width height)
        (gl-make-current gl-area)
        (gl:viewport 0 0 width height)
        ))

    (bnd gl-area :draw
      (gl-make-current gl-area)
      (gl:clear-color 0 0 0 0)
      (gl:clear :color-buffer)
      (gl:enable-client-state :vertex-array)
      (gl:enable-client-state :color-array)
      (gl:bind-gl-vertex-array vertex-array)
      (gl:draw-elements :lines indices-array)
      (gl:flush)
      (gl-swap-buffers gl-area))

    (bnd close :clicked (on-close top-win))

    (bnd top-win :close
      (gl:free-gl-array vertex-array)
      (gl:free-gl-array indices-array))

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
        (setf (gl:glaref vertex-array i 'b) 0)))

    (show top-win)))
