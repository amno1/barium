(in-package #:barium)

(defclass button (widget)
  ((focused :initarg :focused :accessor button-focused)
   (text :initarg :text :accessor button-text)))

(defmethod print-slots :around ((b button) stream)
  (call-next-method b stream)
  (with-slots (focused text) b
    (format stream " FOCUSED=~A TEXT=~S" focused text)))

(defmethod initialize-instance :around
    ((b button)
     &key parent (x 30) (y 150) (width 120) (height 20) (text "Click me!"))

  (call-next-method b :parent parent
                      :x x :y y :width width :height height
                      :background #x444444
                      :event-flags '(:structure-notify
                                     :exposure
                                     :enter-window
                                     :leave-window
                                     :key-press
                                     :key-release
                                     :button-press
                                     :button-release))
  (setf (button-focused b) nil
        (button-text b) text))

(defmethod on-configure-notify ((b button) params)
  (format t "~&button on-configure-notify on ~A~%  ~A~%" b params)
  (dispatch-user-cb b :configure-notify params))

(defmethod on-exposure ((b button) params)
  (format t "~&button on-exposure on ~A~%  ~A~%" b params)
  (let ((xwid (widget-xwin b))
        (gc (xlib:create-gcontext
             :drawable (context-root *context*)
             :font (xlib:font-id (context-font *context*))
             :foreground (if (button-focused b) #x4444ff #x0000cc)
             :background (widget-background b))))
    (xlib:draw-rectangle xwid gc
                         0 0 (1- (widget-width b)) (1- (widget-height b)))
    (xlib:draw-glyphs xwid (context-gc *context*) 1 13 (button-text b))))

(defmethod on-enter-notify ((b button) params)
  (format t "~&button on-enter-notify on ~A~%  ~A~%" b params)
  (setf (button-focused b) t)
  (expose b))

(defmethod on-leave-notify ((b button) params)
  (format t "~&button on-leave-notify on ~A~%  ~A~%" b params)
  (setf (button-focused b) nil)
  (expose b))

;; Invoke user-bound callbacks
(defmethod on-button-press ((b button) params)
  (dispatch-user-cb b :button-press params))

(defmethod on-button-release ((b button) params)
  (dispatch-user-cb b :button-release params))

(defmethod on-key-press ((b button) params)
  (dispatch-user-cb b :key-press params))

(defmethod on-key-release ((b button) params)
  (dispatch-user-cb b :key-release params))
