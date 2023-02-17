(in-package #:barium)

(defclass button (widget)
  ((focused :initarg :focused :accessor button-focused)
   (depressed :initarg :depressed :accessor button-depressed)
   (font :initarg :font :accessor button-font)
   (xft-draw :initarg :xft-draw :accessor xft-draw)
   (text-extents :initarg :text-extents :accessor text-extents)
   (text :initarg :text :accessor button-text)))

(defmethod print-slots ((b button) stream)
  (call-next-method)
  (with-slots (focused depressed text) b
    (format stream " FOCUSED=~A DEPRESSED=~A TEXT=~S" focused depressed text)))

(defmethod initialize-instance :around
    ((b button)
     &key parent (x 0) (y 0) width height font (text "button")
       background)

  (let* ((xft-font (get-xft-font font))
         (tex (xft-text-extents xft-font text))
         (base-width (+ 10 (getf tex :width)))
         (base-height (+ 10 (getf tex :height))))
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
          (slot-value b 'font) xft-font
          (xft-draw b) (xft-draw-create (widget-xwin b))
          (text-extents b) tex
          (button-text b) text)))

(defmethod (setf button-text) (new-text (b button))
  (setf (slot-value b 'text) new-text
        (text-extents b) (xft-text-extents (button-font b) new-text)
        (base-width b) (+ 10 (getf (text-extents b) :width))
        (base-height b) (+ 10 (getf (text-extents b) :height)))
  (queue-redraw b))

(defmethod set-text ((b button) text)
  (setf (button-text b) text))

(defmethod (setf button-font) (new-font (b button))
  (setf (slot-value b 'font) (get-xft-font new-font)
        (text-extents b) (xft-text-extents (button-font b) (button-text b))
        (base-width b) (+ 10 (getf (text-extents b) :width))
        (base-height b) (+ 10 (getf (text-extents b) :height)))
  (queue-redraw b))

(defmethod set-font ((b button) font)
  (setf (button-font b) font))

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
         (text (button-text b))
         (text-x (- (text-x (widget-width b) (text-extents b) :center)
                    (if draw-depressed -1 0)))
         (text-y (+ (text-y (widget-height b) (text-extents b) :center)
                    (if draw-depressed 1 0))))
    (xlib:draw-lines xwid border-rb-gc
                     (list 0 (1- (widget-height b))
                           (1- (widget-width b)) (1- (widget-height b))
                           (1- (widget-width b)) 0))
    (xlib:draw-lines xwid border-lt-gc
                     (list 0 (1- (widget-height b))
                           0 0
                           (1- (widget-width b)) 0))
    (xft-draw-rect (xft-draw b) area-color
                   1 1 (- (widget-width b) 2) (- (widget-height b) 2))
    (xft-draw-string (xft-draw b) (button-font b) #x000000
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
