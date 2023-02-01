(in-package #:barium)

(defvar *context* nil)

(defclass context ()
  ((display :initarg :display :accessor context-display)
   (dpy :initarg :dpy :accessor context-dpy)
   (screen :initarg :screen :accessor context-screen)
   (scr :initarg :scr :accessor context-scr)
   (root :initarg :root :accessor context-root)
   (width :initarg :width :accessor context-width)
   (height :initarg :height :accessor context-height)
   (font :initarg :font :accessor context-font)
   (gc :initarg :gc :accessor context-gc)))

(defmethod print-object ((ctx context) stream)
  (print-unreadable-object (ctx stream :type t)
    (with-slots (display dpy screen scr width height root font gc) ctx
      (format stream "DPY:~S=~A SCR:~A=~A ~Ax~A ROOT=~A FONT=~A GC=~A"
              display dpy screen scr width height root font gc))))

(defmacro with-barium ((&key (display "") (screen 0)) &body body)
  `(let ((dpy (xlib:open-display ,display)))
     (xlib:with-display dpy
       (let* ((scr (nth ,screen (xlib:display-roots dpy)))
              (root (xlib:screen-root scr))
              (width (xlib:screen-width scr))
              (height (xlib:screen-height scr))
              (font (xlib:open-font dpy *font*))
              (black (xlib:screen-black-pixel scr))
              (white (xlib:screen-white-pixel scr))
              (gc (xlib:create-gcontext
                   :drawable root
                   :font (xlib:font-id font)
                   :foreground white
                   :background black))
              (*widget-table* (make-hash-table))
              (*context* (make-instance 'context
                                        :display ,display
                                        :dpy dpy
                                        :screen ,screen
                                        :scr scr
                                        :root root
                                        :width width
                                        :height height
                                        :font font
                                        :gc gc)))
         (unwind-protect (progn ,@body)
           (xlib:close-display dpy))))))
