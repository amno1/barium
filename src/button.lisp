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
  (with-slots (font text padding
               width height x-align y-align
               focus-mouse focus-key depressed key-depressed) b
    (let* ((highlight (or focus-mouse depressed))
           (impressed (or (and focus-mouse depressed) key-depressed))
           (area-color (if highlight #xececec (widget-background b)))
           (border-lt-color (if impressed #x8e8e8e #xffffff))
           (border-rb-color (if impressed #xffffff #x828282)))
      (with-cairo (cr b)
        ;; Clear background
        (set-source-rgb cr area-color)
        (cairo:paint cr)
        ;; Draw right & bottom borders
        (set-source-rgb cr border-rb-color)
        (cairo:move-to cr 0.5d0 (- height 0.5d0))
        (cairo:line-to cr (- width 0.5d0) (- height 0.5d0))
        (cairo:line-to cr (- width 0.5d0) 0.5d0)
        (cairo:stroke-path cr)
        ;; Draw left & top borders
        (set-source-rgb cr border-lt-color)
        (cairo:move-to cr 0.5d0 (- height 1.5d0))
        (cairo:line-to cr 0.5d0 0.5d0)
        (cairo:line-to cr (- width 1.5d0) 0.5d0)
        (cairo:stroke-path cr)
        ;; Render text
        (select-font cr font)
        (let ((tex (cairo:text-extents cr text))
              (offset (if impressed 1 0)))
          (cairo:with-text-extents ((xbr ybr) tex)
            (let ((text-x (+ (text-x width tex x-align padding) offset))
                  (text-y (+ (text-y height tex y-align padding) offset)))
              (cairo:move-to cr (coerce text-x 'double-float) (coerce text-y 'double-float))
              (set-source-rgb cr #x000000)
              (cairo:show-text cr text))))
        ;; Draw focus indicator
        (when focus-key
          (let ((offset (if impressed 2.0d0 3.0d0)))
            (cairo:rectangle cr 1.0d0 1.0d0 (- width offset) (- height offset)))
          (cairo:set-dash cr (list 1))
          (cairo:stroke-path cr))))))

(defmethod on-event :before ((b button) (e enter-notify-event))
  (setf (button-focus-mouse b) t)
  (redraw b))

(defmethod on-event :before ((b button) (e leave-notify-event))
  (setf (button-focus-mouse b) nil)
  (redraw b))

(defmethod on-event :before ((b button) (e focus-in-event))
  (setf (button-focus-key b) t)
  (redraw b))

(defmethod on-event :before ((b button) (e focus-out-event))
  (setf (button-focus-key b) nil)
  (redraw b))

(defmethod on-event :before ((b button) (e button-press-event))
  (with-slots (button) e
    (when (= 1 button)
      (setf (button-depressed b) t)
      (redraw b))))

(defmethod on-event :before ((b button) (e button-release-event))
  (with-slots (button) e
    (when (= 1 button)
      (setf (button-depressed b) nil)
      (redraw b)
      (when (button-focus-mouse b)
        (emit b :clicked)))))

(defmethod on-event :before ((b button) (e key-press-event))
  (with-slots (state keysym) e
    (when (and (= 0 state) (eq :space keysym))
      (setf (button-key-depressed b) t)
      (redraw b))))

(defmethod on-event :before ((b button) (e key-release-event))
  (with-slots (state keysym) e
    (when (and (= 0 state) (eq :space keysym))
      (setf (button-key-depressed b) nil)
      (redraw b)
      (emit b :clicked))))
