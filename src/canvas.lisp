(in-package #:barium)

;; Superclass for all Cairo-drawable widgets

(defclass canvas (widget)
  ((cairo-surface :initarg :cairo-surface :accessor cairo-surface)))

(defmethod initialize-instance :after
    ((c canvas)
     &key width height base-width base-height visual)

  (let ((dpy (context-dpy *context*)))
    (setf (cairo-surface c)
          (cairo:xlib-surface-create
           dpy
           (widget-xwin c)
           (or visual (xlib:default-visual dpy 0))
           (or base-width width)
           (or base-height height)))))

(defmethod on-event :before ((c canvas) (e resize-event))
  (with-slots (width height) e
    (cairo:xlib-surface-set-size (cairo-surface c) width height)))

(defmethod on-event :before ((c canvas) (e destroy-notify-event))
  (when (cairo-surface c)
    (cairo:surface-destroy (cairo-surface c))
    (setf (cairo-surface c) nil)))

(defmacro with-cairo ((cr canvas) &body body)
  `(cairo:with-context (,cr (cairo-surface ,canvas))
     ,@body))
