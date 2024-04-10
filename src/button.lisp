(in-package #:barium)

(defclass button (label kbd-receiver)
  ((focus-mouse :initform nil :accessor button-focus-mouse)
   (focus-key :initform nil :accessor button-focus-key)
   (depressed :initform nil :accessor button-depressed)
   (key-depressed :initform nil :accessor button-key-depressed)))

(defmethod print-slots :after ((b button) stream)
  (with-slots (focus-mouse focus-key depressed key-depressed) b
    (format stream " FOCUS-MOUSE=~A FOCUS-KEY=~A DEPRESSED=~A KEY-DEPRESSED=~A"
            focus-mouse focus-key depressed key-depressed)))

(defmethod initialize-instance :around
    ((b button)
     &rest args
     &key (text "button") (padding 7) (x-align :center) (y-align :center)
       (event-flags '(:structure-notify-mask
                      :exposure-mask
                      :enter-window-mask
                      :leave-window-mask
                      :focus-change-mask
                      :key-press-mask
                      :key-release-mask
                      :button-press-mask
                      :button-release-mask)))

  (setf (getf args :text) text
        (getf args :padding) padding
        (getf args :x-align) x-align
        (getf args :y-align) y-align
        (getf args :event-flags) event-flags)
  (apply #'call-next-method b args))

(defmethod draw ((b button))
  (with-slots (xwin width height font text
               (dw xft-draw) (exts text-extents) x-align y-align padding
               focus-mouse focus-key depressed key-depressed) b
    (let* ((highlight (or focus-mouse depressed))
           (impressed (or (and focus-mouse depressed) key-depressed))
           (area-color (if highlight #xececec (widget-background b)))
           (border-lt-color (if impressed #x8e8e8e #xffffff))
           (border-rb-color (if impressed #xffffff #x828282))
           (border-lt-gc (make-gc :foreground border-lt-color))
           (border-rb-gc (make-gc :foreground border-rb-color))
           (key-focus-gc (make-gc :foreground #x000000
                                  :background area-color
                                  :line-style :on-off-dash :dashes 1
                                  :line-width 1))
           (text-x (+ (text-x width exts x-align padding)
                      (if impressed 1 0)))
           (text-y (+ (text-y height exts y-align padding)
                      (if impressed 1 0))))
      (xlib:draw-lines (context-dpy *context*) xwin border-rb-gc
                       (list 0 (1- height) (1- width) (1- height) (1- width) 0))
      (xlib:draw-lines (context-dpy *context*) xwin border-lt-gc
                       (list 0 (1- height) 0 0 (1- width) 0))
      (xft:draw-rect dw area-color 1 1 (- width 2) (- height 2))
      (xft:draw-string dw font #x000000 text-x text-y text)
      (when focus-key
        (xlib:draw-rectangle (context-dpy *context*) xwin key-focus-gc
                             1 1 (- width 3) (- height 3))))))

(defmethod on-event :before ((b button) (e enter-notify-event))
  (setf (button-focus-mouse b) t)
  (queue-redraw b))

(defmethod on-event :before ((b button) (e leave-notify-event))
  (setf (button-focus-mouse b) nil)
  (queue-redraw b))

(defmethod on-event :before ((b button) (e focus-in-event))
  (setf (button-focus-key b) t)
  (queue-redraw b))

(defmethod on-event :before ((b button) (e focus-out-event))
  (setf (button-focus-key b) nil)
  (queue-redraw b))

(defmethod on-event :before ((b button) (e button-press-event))
  (with-slots (button) e
    (when (= 1 button)
      (setf (button-depressed b) t)
      (queue-redraw b))))

(defmethod on-event :before ((b button) (e button-release-event))
  (with-slots (button) e
    (when (= 1 button)
      (setf (button-depressed b) nil)
      (queue-redraw b)
      (when (button-focus-mouse b)
        (emit b :clicked)))))

(defmethod on-event :before ((b button) (e key-press-event))
  (with-slots (state keysym) e
    (when (and (= 0 state) (eq :space keysym))
      (setf (button-key-depressed b) t)
      (queue-redraw b))))

(defmethod on-event :before ((b button) (e key-release-event))
  (with-slots (state keysym) e
    (when (and (= 0 state) (eq :space keysym))
      (setf (button-key-depressed b) nil)
      (queue-redraw b)
      (emit b :clicked))))
