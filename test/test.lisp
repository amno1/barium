(defpackage :barium-test
  (:use #:cl #:xlib #:barium)
  (:export
   #:test-top-window))

(in-package #:barium-test)

(defun trace-evt (win evt params)
  (format t "~&evt on ~A:~%   ~A ~A~%" win evt params)
  (when (and (eq evt :button-press)
             (= (second params) 3))
    (exit-loop)))

(defun test-top-window ()
  (init)
  (let ((top-win (make-instance 'top-window :title "Barium test")))
    ;(bind top-win :configure-notify #'trace-evt)
    (bind top-win :exposure #'trace-evt)
    (bind top-win :key-press #'trace-evt)
    (bind top-win :key-release #'trace-evt)
    (bind top-win :button-press #'trace-evt)
    (bind top-win :button-release #'trace-evt)
    (format t "Created: ~A~%" top-win)
    (show top-win)
    (event-loop :timeout 0.5)
    (hide top-win)
    (destroy top-win)))
