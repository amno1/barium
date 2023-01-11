(in-package #:barium)

(defclass widget ()
  ((xwin :initarg :xwin :initform nil :accessor widget-xwin)))

(defmethod print-object ((w widget) stream)
  (print-unreadable-object (w stream :type t)
    (with-slots (xwin) w
      (format stream "XWIN=~A" xwin))))

(defmethod show ((w widget))
  (xlib:map-window (widget-xwin w)))

(defmethod hide ((w widget))
  (xlib:unmap-window (widget-xwin w)))

(defmethod destroy ((w widget))
  (xlib:destroy-window (widget-xwin w))
  (setf (widget-xwin w) nil))
