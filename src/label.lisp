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

(defmethod (setf label-text) (new-text (l label))
  (setf (slot-value l 'text) new-text)
  (expose l))

(defmethod on-configure-notify ((l label) params)
  (format t "~&label on-configure-notify on ~A~%  ~A~%" l params)
  (dispatch-user-cb l :configure-notify params))

(defmethod on-exposure ((l label) params)
  (format t "~&label on-exposure on ~A~%  ~A~%" l params)
  (let* ((xwid (widget-xwin l))
         (area-color (widget-background l))
         (area-gc (xlib:create-gcontext
                   :drawable (context-root *context*)
                   :font (xlib:font-id (context-font *context*))
                   :foreground area-color))
         (text-gc (xlib:create-gcontext
                   :drawable (context-root *context*)
                   :font (xlib:font-id (context-font *context*))
                   :foreground #xffffff
                   :background area-color)))
    (xlib:draw-rectangle xwid area-gc
                         0 0 (widget-width l) (widget-height l) t)
    (xlib:draw-glyphs (widget-xwin l) text-gc 1 13 (label-text l))))

(defmethod on-enter-notify ((l label) params)
  (format t "~&label on-enter-notify on ~A~%  ~A~%" l params))

(defmethod on-leave-notify ((l label) params)
  (format t "~&label on-leave-notify on ~A~%  ~A~%" l params))
