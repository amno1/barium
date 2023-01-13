(in-package #:barium)

(defclass label (widget)
  ((text :initarg :text :accessor label-text)))

(defmethod print-slots :around ((l label) stream)
  (call-next-method l stream)
  (with-slots (text) l
      (format stream " TEXT=~S" text)))

(defmethod initialize-instance :around
    ((l label)
     &key parent (x 30) (y 50) (width 100) (height 16) (text "Are we there yet?"))

  (call-next-method l :parent parent
                      :x x :y y :width width :height height
                      :background #x444444
                      :event-flags '(:structure-notify
                                     :exposure
                                     :enter-window
                                     :leave-window))
  (setf (label-text l) text))

(defmethod on-configure-notify ((l label) params)
  (format t "~&label on-configure-notify on ~A~%  ~A~%" l params)
  (dispatch-user-cb l :configure-notify params))

(defmethod on-exposure ((l label) params)
  (format t "~&label on-exposure on ~A~%  ~A~%" l params)
  (xlib:draw-glyphs (widget-xwin l) (context-gc *context*)
                    1 13 (label-text l)))

(defmethod on-enter-notify ((l label) params)
  (format t "~&label on-enter-notify on ~A~%  ~A~%" l params))

(defmethod on-leave-notify ((l label) params)
  (format t "~&label on-leave-notify on ~A~%  ~A~%" l params))
