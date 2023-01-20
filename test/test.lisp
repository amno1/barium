(defpackage :barium-test
  (:use #:cl #:xlib #:barium)
  (:nicknames #:ba-test)
  (:export
   #:test-top-window #:test-grid #:test-grid-2))

(in-package #:barium-test)

(setf *print-circle* t)

(defun trace-evt (win evt params)
  (format t "~&evt on ~A:~%   ~A ~A~%" win evt params))

(defun test-top-window ()
  (init)
  (let* ((top-win (make-instance 'top-window :width 300 :height 300
                                             :title "Barium test"))
         (label (make-instance 'label :parent top-win :x 30 :y 50))
         (label2 (make-instance 'label :parent top-win :x 60 :y 100 :width 200
                                       :text "Are we there yet?"))
         (button (make-instance 'button :parent top-win :x 30 :y 150
                                        :text "Click me!")))
    (bind top-win :configure-notify
      #'(lambda (win evt params)
          (trace-evt win evt params)
          (destructuring-bind (x y width height) params
            (declare (ignore x y))
            (set-text label (format nil "~Ax~A" width height)))))
    (bind top-win :exposure #'trace-evt)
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
    (bind button :button-press
      #'(lambda (win evt params)
          (trace-evt win evt params)
          (cond ((= (second params) 1)
                 (set-text button "Clicked!")
                 (set-text label2 "Getting there..."))
                ((= (second params) 2)
                 (set-x label 50)
                 (set-width label2 220))
                ((= (second params) 3)
                 (exit-loop)))))
    (bind button :button-release #'trace-evt)
    (format t "Created: ~A~%" top-win)
    (show top-win)
    (event-loop :timeout 0.5)
    (hide top-win)
    (destroy top-win)))

(defun test-grid ()
  (init)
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

    (bind no-but :button-press
      #'(lambda (win evt params)
          (trace-evt win evt params)
          (set-text label "Oh come on !!!")))
    (bind yes-but :button-press
      #'(lambda (win evt params)
          (trace-evt win evt params)
          (exit-loop)))

    (show top-win)
    (event-loop :timeout 0.5)
    (hide top-win)
    (destroy top-win)))

(defun test-grid-2 ()
  (init)
  (let* ((top-win (make-instance 'top-window :title "Barium test"))
         (frame (make-instance 'label :parent top-win
                                      :text "Frame"))
         (name-label (make-instance 'label :parent top-win
                                      :text "Name"))
         (name (make-instance 'label :parent top-win
                                     :text "Text entry"))
         (cb-1 (make-instance 'button :parent top-win :text "One"))
         (cb-2 (make-instance 'button :parent top-win :text "Two"))
         (cb-3 (make-instance 'button :parent top-win :text "Three"))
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

    (bind cb-1 :button-press
      #'(lambda (win evt params)
          (declare (ignore win evt params))
          (set-width top-win 300)
          (set-height top-win 150)))

    (bind ok :button-press
      #'(lambda (win evt params)
          (declare (ignore win evt params))
          (exit-loop)))

    (show top-win)
    (event-loop :timeout 0.5)
    (hide top-win)
    (destroy top-win)))
