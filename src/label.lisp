(in-package #:barium)

(defclass label (widget)
  ((text :initarg :text :accessor label-text)))

(defmethod print-slots ((l label) stream)
  (call-next-method)
  (with-slots (text) l
      (format stream " TEXT=~S" text)))

(defmethod initialize-instance :around
    ((l label)
     &key parent x y width height (text "label"))

  (let ((base-width (text-width text))
        (base-height (text-height text)))
    (call-next-method l :parent parent
                        :x x :y y
                        :base-width base-width :base-height base-height
                        :req-width width :req-height height
                        :background #x444444
                        :event-flags '(:structure-notify
                                       :exposure
                                       :enter-window
                                       :leave-window))
    (setf (label-text l) text)))

(defmethod (setf label-text) (new-text (l label))
  (setf (slot-value l 'text) new-text
        (base-width l) (text-width new-text)
        (base-height l) (text-height new-text))
  (queue-redraw l))

(defmethod set-text ((l label) text)
  (setf (label-text l) text))

(defmethod on-configure-notify ((l label) params)
  (format t "~&label on-configure-notify on ~A~%  ~A~%" l params)
  (dispatch-user-cb l :configure-notify params))

(defmethod draw ((l label))
  (format t "~&draw label: ~A~%" l)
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
                   :background area-color))
         (text (label-text l)))
    (xlib:draw-rectangle xwid area-gc
                         0 0 (widget-width l) (widget-height l) t)
    (xlib:draw-glyphs (widget-xwin l) text-gc 0 +text-baseline+ text)))

(defmethod on-enter-notify ((l label) params)
  (format t "~&label on-enter-notify on ~A~%  ~A~%" l params))

(defmethod on-leave-notify ((l label) params)
  (format t "~&label on-leave-notify on ~A~%  ~A~%" l params))
