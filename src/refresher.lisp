(in-package #:barium)

;; Base class for widgets with a need for per-frame refresh (animations, etc.)
(defclass refresher ()
  ((refresh-enabled :initform nil
                    :initarg :refresh-enabled
                    :accessor refresh-enabled)
   (refresh-fun :initform nil
                :initarg :refresh-fun
                :accessor refresh-fun)))

(defmethod (setf refresh-enabled) (new-value (w refresher))
  (if new-value
      (enable-refresh w)
      (disable-refresh w))
  (setf (slot-value w 'refresh-enabled) new-value))

(defmethod on-event :before ((w refresher) (e destroy-notify-event))
  (setf (refresh-enabled w) nil))

(defmethod refresh ((w refresher))
  (with-slots (refresh-enabled refresh-fun) w
    (when (and refresh-enabled refresh-fun)
      (funcall refresh-fun))))

;; API functions
(defmethod refresh-enable ((w refresher))
  (setf (refresh-enabled w) t))
(defmethod refresh-disable ((w refresher))
  (setf (refresh-enabled w) nil))

(defmacro with-refresh (w &body body)
  `(setf (refresh-fun ,w) #'(lambda () ,@body)))
