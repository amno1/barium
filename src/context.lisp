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
    :initform (error "Missing mandatory slot: height"))
   (font
    :initarg :font :accessor context-font
    :initform (error "Missing mandatory slot: font"))
   (gc
    :initarg :gc :accessor context-gc
    :initform (error "Missing mandatory slot: gc"))))

(defmethod print-object ((ctx context) stream)
  (print-unreadable-object (ctx stream :type t)
    (with-slots (display dpy screen scr width height root font gc) ctx
      (format stream "DPY:~S=~A SCR:~A=~A ~Ax~A ROOT=~A FONT=~A GC=~A"
              display dpy screen scr width height root font gc))))


(defun init (&key (display "") (screen 0))
  (when *context*
    (close-display (context-dpy *context*)))
  (setf *widget-table* (make-hash-table) ;; FIXME see top of widget.lisp
        *user-dispatch-table* (make-hash-table :test 'equal))
  (let* ((dpy (open-display display))
         (scr (nth screen (display-roots dpy)))
         (root (xlib:screen-root scr))
         (width (screen-width scr))
         (height (screen-height scr))
         (font (xlib:open-font dpy *font*))
         (black (xlib:screen-black-pixel scr))
         (white (xlib:screen-white-pixel scr))
         (gc (xlib:create-gcontext
              :drawable root
              :font (xlib:font-id font)
              :foreground white
              :background black)))
    (setf *context* (make-instance 'context
                                   :display display
                                   :dpy dpy
                                   :screen screen
                                   :scr scr
                                   :root root
                                   :width width
                                   :height height
                                   :font font
                                   :gc gc))))
