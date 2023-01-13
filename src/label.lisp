(in-package #:barium)

(defclass label (widget)
  ((parent :initarg :parent :initform nil :accessor label-parent)
   (text :initarg :text :initform "" :accessor label-text)))

(defmethod print-object ((l label) stream)
  (print-unreadable-object (l stream :type t)
    (with-slots (xwin x y width height parent text) l
      (format stream "XWIN=~A ~Ax~A at ~Ax~A PARENT=~A TEXT=~S"
              xwin width height x y parent text))))

(defmethod initialize-instance :after
    ((l label)
     &key parent (x 30) (y 50) (width 100) (height 16) (text "Are we there yet?"))

  (let* ((xwin (xlib:create-window
                :parent (widget-xwin parent)
                :x x :y y :width width :height height
                :background #x444444
                :event-mask (xlib:make-event-mask :structure-notify
                                                  :exposure
                                                  :enter-window
                                                  :leave-window))))
    (setf (widget-xwin l) xwin
          (widget-x l) x
          (widget-y l) y
          (widget-width l) width
          (widget-height l) height
          (label-text l) text
          (gethash (window-id xwin) *widget-table*) l)))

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
