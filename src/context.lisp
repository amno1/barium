(in-package #:barium)

(defvar *context* nil)

(defclass context ()
  ((display
    :initarg :display :accessor context-display
    :initform (error "Missing mandatory slot: display"))
   (dpy
    :initarg :dpy :accessor context-dpy
    :initform (error "Missing mandatory slot: dpy"))
   (screen
    :initarg :screen :accessor context-screen
    :initform (error "Missing mandatory slot: screen"))
   (scr
    :initarg :scr :accessor context-scr
    :initform (error "Missing mandatory slot: scr"))
   (root
    :initarg :root :accessor context-root
    :initform (error "Missing mandatory slot: root"))
   (width
    :initarg :width :accessor context-width
    :initform (error "Missing mandatory slot: width"))
   (height
    :initarg :height :accessor context-height
    :initform (error "Missing mandatory slot: height"))))

(defmethod print-object ((ctx context) stream)
  (print-unreadable-object (ctx stream :type t)
    (with-slots (display dpy screen scr width height root) ctx
      (format stream "DPY:~S=~A SCR:~A=~A ~Ax~A ROOT=~A"
              display dpy screen scr width height root))))


(defun init (&key (display "") (screen 0))
  (when *context*
    (close-display (context-dpy *context*)))
  (let* ((dpy (open-display display))
         (scr (nth screen (display-roots dpy)))
         (root (xlib:screen-root scr))
         (width (screen-width scr))
         (height (screen-height scr)))
    (setf *context* (make-instance 'context
                                   :display display
                                   :dpy dpy
                                   :screen screen
                                   :scr scr
                                   :root root
                                   :width width
                                   :height height))))
