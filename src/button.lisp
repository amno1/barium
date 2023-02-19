(in-package #:barium)

(defclass button (label)
  ((focused :initform nil :initarg :focused :accessor button-focused)
   (depressed :initform nil :initarg :depressed :accessor button-depressed)))

(defmethod print-slots ((b button) stream)
  (call-next-method)
  (with-slots (focused depressed text) b
    (format stream " FOCUSED=~A DEPRESSED=~A" focused depressed)))

(defmethod initialize-instance :around
    ((b button)
     &rest args
     &key (text "button") (padding 7) (x-align :center) (y-align :center)
       (event-flags '(:structure-notify
                      :exposure
                      :enter-window
                      :leave-window
                      :key-press
                      :key-release
                      :button-press
                      :button-release)))

  (setf (getf args :text) text
        (getf args :padding) padding
        (getf args :x-align) x-align
        (getf args :y-align) y-align
        (getf args :event-flags) event-flags)
  (apply #'call-next-method (cons b args)))

(defmethod draw ((b button))
  (let* ((xwid (widget-xwin b))
         (draw-focused (or (button-focused b) (button-depressed b)))
         (draw-depressed (and (button-focused b) (button-depressed b)))
         (area-color (if draw-focused #xececec (widget-background b)))
         (border-lt-color (if draw-depressed #x8e8e8e #xffffff))
         (border-rb-color (if draw-depressed #xffffff #x828282))
         (border-lt-gc (xlib:create-gcontext
                        :drawable (context-root *context*)
                        :foreground border-lt-color))
         (border-rb-gc (xlib:create-gcontext
                        :drawable (context-root *context*)
                        :foreground border-rb-color))
         (text (label-text b))
         (text-x (+ (text-x (widget-width b) (label-extents b) (x-align b)
                            (label-padding b))
                    (if draw-depressed 1 0)))
         (text-y (+ (text-y (widget-height b) (label-extents b) (y-align b)
                            (label-padding b))
                    (if draw-depressed 1 0))))
    (xlib:draw-lines xwid border-rb-gc
                     (list 0 (1- (widget-height b))
                           (1- (widget-width b)) (1- (widget-height b))
                           (1- (widget-width b)) 0))
    (xlib:draw-lines xwid border-lt-gc
                     (list 0 (1- (widget-height b))
                           0 0
                           (1- (widget-width b)) 0))
    (xft-draw-rect (label-draw b) area-color
                   1 1 (- (widget-width b) 2) (- (widget-height b) 2))
    (xft-draw-string (label-draw b) (label-font b) #x000000
                     text-x text-y text)))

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
