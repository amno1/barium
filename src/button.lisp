(in-package #:barium)

(defclass button (widget)
  ((focused :initarg :focused :accessor button-focused)
   (depressed :initarg :depressed :accessor button-depressed)
   (text :initarg :text :accessor button-text)))

(defmethod print-slots ((b button) stream)
  (call-next-method)
  (with-slots (focused depressed text) b
    (format stream " FOCUSED=~A DEPRESSED=~A TEXT=~S" focused depressed text)))

(defmethod initialize-instance :around
    ((b button)
     &key parent x y width height (text "button"))

  (let ((base-width (+ 10 (text-width text)))
        (base-height (+ 10 (text-height text))))
    (call-next-method b :parent parent
                        :x x :y y
                        :base-width base-width :base-height base-height
                        :req-width width :req-height height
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
          (button-depressed b) nil
          (button-text b) text)))

(defmethod (setf button-text) (new-text (b button))
  (setf (slot-value b 'text) new-text
        (base-width b) (+ 10 (text-width new-text))
        (base-height b) (+ 10 (text-height new-text)))
  (queue-redraw b))

(defmethod set-text ((b button) text)
  (setf (button-text b) text))

(defmethod on-configure-notify ((b button) params)
  (format t "~&button on-configure-notify on ~A~%  ~A~%" b params)
  (dispatch-user-cb b :configure-notify params))

(defmethod draw ((b button))
  (format t "~&draw button ~A~%" b)
  (let* ((xwid (widget-xwin b))
         (area-color (if (button-depressed b) #x666666 (widget-background b)))
         (border-color (if (button-focused b) #x4444ff #x0000cc))
         (border-gc (xlib:create-gcontext
                    :drawable (context-root *context*)
                    :font (xlib:font-id (context-font *context*))
                    :foreground border-color))
         (area-gc (xlib:create-gcontext
                   :drawable (context-root *context*)
                   :font (xlib:font-id (context-font *context*))
                   :foreground area-color))
         (text-gc (xlib:create-gcontext
                   :drawable (context-root *context*)
                   :font (xlib:font-id (context-font *context*))
                   :foreground #xffffff
                   :background area-color))
         (text (button-text b))
         (text-w (text-width text))
         (text-h (text-height text))
         (text-x (- (/ (widget-width b) 2) (/ text-w 2)))
         (text-y (+ +text-baseline+ (- (/ (widget-height b) 2) (/ text-h 2)))))
    (xlib:draw-rectangle xwid area-gc
                         0 0 (widget-width b) (widget-height b) t)
    (xlib:draw-rectangle xwid border-gc
                         0 0 (1- (widget-width b)) (1- (widget-height b)))
    (xlib:draw-glyphs xwid text-gc text-x text-y text)))

(defmethod on-enter-notify ((b button) params)
  (format t "~&button on-enter-notify on ~A~%  ~A~%" b params)
  (setf (button-focused b) t)
  (queue-redraw b))

(defmethod on-leave-notify ((b button) params)
  (format t "~&button on-leave-notify on ~A~%  ~A~%" b params)
  (setf (button-focused b) nil)
  (queue-redraw b))

;; Invoke user-bound callbacks
(defmethod on-button-press ((b button) params)
  (setf (button-depressed b) t)
  (queue-redraw b)
  (dispatch-user-cb b :button-press params))

(defmethod on-button-release ((b button) params)
  (setf (button-depressed b) nil)
  (queue-redraw b)
  (dispatch-user-cb b :button-release params))

(defmethod on-key-press ((b button) params)
  (dispatch-user-cb b :key-press params))

(defmethod on-key-release ((b button) params)
  (dispatch-user-cb b :key-release params))
