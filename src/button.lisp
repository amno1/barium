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
     &key parent (x 0) (y 0) width height (text "button") background)

  (let ((base-width (+ 10 (text-width text)))
        (base-height (+ 10 (text-height text))))
    (call-next-method b :parent parent
                        :x x :y y
                        :base-width base-width :base-height base-height
                        :req-width width :req-height height
                        :background background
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

(defmethod draw ((b button))
  (let* ((xwid (widget-xwin b))
         (draw-focused (or (button-focused b) (button-depressed b)))
         (draw-depressed (and (button-focused b) (button-depressed b)))
         (area-color (if draw-focused #xececec (widget-background b)))
         (border-lt-color (if draw-depressed #x8e8e8e #xffffff))
         (border-rb-color (if draw-depressed #xffffff #x828282))
         (border-lt-gc (xlib:create-gcontext
                        :drawable (context-root *context*)
                        :font (xlib:font-id (context-font *context*))
                        :foreground border-lt-color))
         (border-rb-gc (xlib:create-gcontext
                        :drawable (context-root *context*)
                        :font (xlib:font-id (context-font *context*))
                        :foreground border-rb-color))
         (area-gc (xlib:create-gcontext
                   :drawable (context-root *context*)
                   :font (xlib:font-id (context-font *context*))
                   :foreground area-color))
         (text-gc (xlib:create-gcontext
                   :drawable (context-root *context*)
                   :font (xlib:font-id (context-font *context*))
                   :foreground #x000000
                   :background area-color))
         (text (button-text b))
         (text-w (text-width text))
         (text-h (text-height text))
         (text-x (- (truncate (/ (widget-width b) 2))
                    (truncate (/ text-w 2))
                    (if draw-depressed -1 0)))
         (text-y (+ +text-baseline+
                    (- (truncate (/ (widget-height b) 2))
                       (truncate (/ text-h 2)))
                    (if draw-depressed 1 0))))
    (xlib:draw-rectangle xwid area-gc
                         0 0 (widget-width b) (widget-height b) t)
    (xlib:draw-lines xwid border-rb-gc
                     (list 0 (1- (widget-height b))
                           (1- (widget-width b)) (1- (widget-height b))
                           (1- (widget-width b)) 0))
    (xlib:draw-lines xwid border-lt-gc
                     (list 0 (1- (widget-height b))
                           0 0
                           (1- (widget-width b)) 0))
    (xlib:draw-glyphs xwid text-gc text-x text-y text)))

(defmethod on-enter-notify ((b button) params)
  (setf (button-focused b) t)
  (queue-redraw b))

(defmethod on-leave-notify ((b button) params)
  (setf (button-focused b) nil)
  (queue-redraw b))

(defmethod on-button-press ((b button) params)
  (when (= 1 (second params))
    (setf (button-depressed b) t)
    (queue-redraw b))
  (emit b :button-press params))

(defmethod on-button-release ((b button) params)
  (when (= 1 (second params))
    (setf (button-depressed b) nil)
    (queue-redraw b)
    (when (button-focused b)
      (emit b :clicked nil)))
  (emit b :button-release params))
