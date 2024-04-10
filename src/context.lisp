(in-package #:barium)

(defvar *context* nil)

(defclass context ()
  ((display :initarg :display :accessor context-display)
   (dpy :initarg :dpy :accessor context-dpy)
   (screen :initarg :screen :accessor context-screen)
   (scr :initarg :scr :accessor context-scr)
   (root :initarg :root :accessor context-root)
   (width :initarg :width :accessor context-width)
   (height :initarg :height :accessor context-height)))

(defmethod print-object ((ctx context) stream)
  (print-unreadable-object (ctx stream :type t)
    (with-slots (display dpy screen scr width height root) ctx
      (format stream "DPY:~S=~A SCR:~A=~A ~Ax~A ROOT=~A"
              display dpy screen scr width height root))))

;; FIXME: cache and free GCs as appropriate
(defun make-gc (&rest args)
  (apply #'xlib:create-gc (context-dpy *context*) (context-root *context*) args))

(defmacro with-barium (() &body body)
  `(xlib:with-current-display dpy
     (let* ((screen (xlib:default-screen dpy))
            (root (xlib:default-root-window dpy))
            (width (xlib:display-width dpy screen))
            (height (xlib:display-height dpy screen))
            (*widget-table* (make-hash-table))
            (*context* (make-instance 'context
                                      :display nil
                                      :dpy dpy
                                      :screen screen
                                      :scr nil
                                      :root root
                                      :width width
                                      :height height))
            ;; FIXME: these are defvar'd in event-loop.
            ;; Perhaps they should be part of the context?
            (*refresh-list* nil)
            (*grid-layout-list* nil)
            (*grid-resize-list* nil)
            (*set-geometry-list* nil)
            (*redraw-list* nil)
            (*destroy-list* nil))
       ,@body)))
