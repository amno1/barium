(in-package #:barium)

(defclass xft-drawable (widget)
  ((xft-drawable :initarg :xft-drawable :accessor xft-drawable)))

(defmethod initialize-instance :after
    ((d xft-drawable)
     &key)

  (setf (xft-drawable d) (xft:draw-create (context-dpy *context*) (widget-xwin d))))

(defmethod destroy :before ((d xft-drawable))
  (xft:draw-destroy (xft-drawable d)))
