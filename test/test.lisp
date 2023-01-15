(defpackage :barium-test
  (:use #:cl #:xlib #:barium)
  (:nicknames #:ba-test)
  (:export
   #:test-top-window))

(in-package #:barium-test)

(setf *print-circle* t)

(defun trace-evt (win evt params)
  (format t "~&evt on ~A:~%   ~A ~A~%" win evt params))

(defun test-top-window ()
  (init)
  (let* ((top-win (make-instance 'top-window :title "Barium test"))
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
