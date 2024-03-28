(in-package #:barium-test)

(defun test-with-new-barium ()
  (ba::with-barium ()
      (format t "context: ~A~%" ba::*context*)))

(define-barium-test test-empty-window ()
  (let* ((top-win (make-instance 'top-window :width 300 :height 300
                                             :title "Barium test")))
    (bind top-win :configure-notify
          #'(lambda (win evt params cb-data)
              (trace-evt win evt params cb-data)
              (destructuring-bind (x y width height) params
                (declare (ignore x y))
                (format t "~Ax~A~%" width height))))
    (bind top-win :key-press #'trace-evt)
    (bind top-win :key-release #'trace-evt)
    ;(bind top-win :button-press #'trace-evt)
    (bind top-win :button-release #'trace-evt)
    (bind top-win :enter-notify #'trace-evt)
    (bind top-win :leave-notify #'trace-evt)
    (bind top-win :focus-in #'trace-evt)
    (bind top-win :focus-out #'trace-evt)
    (format t "Created: ~A~%" top-win)

    (bind top-win :button-press
          #'(lambda (win evt params cb-data)
              (declare (ignorable win evt cb-data))
              (format t "button-press: ~A~%" params)
              (let ((gc (make-gc :foreground #xff8800
                                 :background #x002287
                                 :line-style :on-off-dash
                                 :line-width 2
                                 )))
                (format t "gc: ~A~%" gc)
                (xlib:draw-rectangle (ba::context-dpy ba::*context*)
                                     (widget-xwin top-win)
                                     gc
                                     30 60 120 200)

                ;;(xlib:fill-rectangle (ba::context-dpy ba::*context*)
                ;;                     (widget-xwin top-win)
                ;;                     gc
                ;;                     30 60 120 200)

                ;;(xlib:draw-line (ba::context-dpy ba::*context*)
                ;;                (widget-xwin top-win)
                ;;                gc
                ;;                30 60 120 200)

                (xlib:draw-lines (ba::context-dpy ba::*context*)
                                 (widget-xwin top-win)
                                 gc
                                 (list 0 0 30 60 30 120 50 77 120 200))
                )))

    (show top-win)))
