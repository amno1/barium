(in-package #:barium)

(defclass scrollbar (canvas)
  ((min :initform 0 :initarg :min :accessor scrollbar-min)
   (max :initform 100 :initarg :max :accessor scrollbar-max)
   (page :initform 10 :initarg :page :accessor scrollbar-page)
   (step :initform 1 :initarg :step :accessor scrollbar-step)
   (current :initform 0 :initarg :current :accessor scrollbar-current)))

(defmethod sanitize-values ((s scrollbar))
  (with-slots (min max current page step) s
    (setf max (max (1+ min) max)
          page (max 1 (min page (- max min)))
          step (max 1 (min step page))
          current (max min (min current (- max page))))))


(defmethod (setf scrollbar-min) (new-min (s scrollbar))
  (setf (slot-value s 'min) new-min)
  (sanitize-values s)
  (redraw s))

(defmethod set-min ((s scrollbar) min)
  (setf (scrollbar-min s) min))


(defmethod (setf scrollbar-max) (new-max (s scrollbar))
  (setf (slot-value s 'max) new-max)
  (sanitize-values s)
  (redraw s))

(defmethod set-max ((s scrollbar) max)
  (setf (scrollbar-max s) max))


(defmethod (setf scrollbar-page) (new-page (s scrollbar))
  (setf (slot-value s 'page) new-page)
  (sanitize-values s)
  (redraw s))

(defmethod set-page ((s scrollbar) page)
  (setf (scrollbar-page s) page))


(defmethod (setf scrollbar-step) (new-step (s scrollbar))
  (setf (slot-value s 'step) new-step)
  (sanitize-values s)
  (redraw s))

(defmethod set-step ((s scrollbar) step)
  (setf (scrollbar-step s) step))


(defmethod (setf scrollbar-current) (new-current (s scrollbar))
  (with-slots (current) s
    (let ((old-current current))
      (setf current new-current)
      (sanitize-values s)
      (unless (= current old-current)
        (emit s :value-changed)
        (redraw s)))))

(defmethod set-current ((s scrollbar) current)
  (setf (scrollbar-current s) current))


(defclass hscrollbar (scrollbar)
  ((thumb-grabbed :initform nil)
   (thumb-grab-x :initform 0)))

(defmethod initialize-instance :around
    ((hs hscrollbar)
     &rest args
     &key (color (get-prop-value :ui.button.text-color))
       (event-flags '(:structure-notify-mask
                      :exposure-mask
                      :enter-window-mask
                      :leave-window-mask
                      :focus-change-mask
                      :key-press-mask
                      :key-release-mask
                      :button-press-mask
                      :button-release-mask
                      :button1-motion-mask)))

  (setf (getf args :color) color
        (getf args :event-flags) event-flags)
  (apply #'call-next-method hs args))

(defmethod track-width ((hs hscrollbar))
  (with-slots (width height) hs
    (- width (* 2 height))))

(defmethod thumb-width ((hs hscrollbar))
  (with-slots (min max page) hs
    (let* ((track-w (track-width hs))
           (range (max 1 (- max min))))
      (max 5 (min (* track-w (/ page range)) track-w)))))

(defmethod thumb-x ((hs hscrollbar))
  (with-slots (min max page current height) hs
    (let* ((track-w (track-width hs))
           (range (max 1 (- max min)))
           (thumb-w (thumb-width hs)))
      (+ height
         (* (- track-w thumb-w) (/ (- current min) (max 1 (- range page))))))))

(defmethod x-to-current ((hs hscrollbar) x)
  (with-slots (min max page height) hs
    (let* ((track-w (track-width hs))
           (range (max 1 (- max min)))
           (thumb-w (thumb-width hs)))
      (round (+ min
                (* (- range page) (/ (- x height)
                                     (max 1 (- track-w thumb-w)))))))))

(defmethod draw ((hs hscrollbar))
  (with-slots (min max current page step width height (bg background)) hs
    (let* ((track-w (track-width hs))
           (thumb-w (thumb-width hs))
           (thumb-x (thumb-x hs))
           (mid-y (- (/ height 2) 0.5))
           (light (rgb-adjust-lumi bg 1.1))
           (track-color (rgb-adjust-lumi bg 0.9))
           (dark (rgb-adjust-lumi bg 0.3)))
      (with-cairo (cr hs)
        ;; Draw left-button
        (set-source-rgb cr bg)
        (cairo:rectangle cr 0 0 height height)
        (cairo:fill-path cr)
        (draw-border cr 0 0 height height bg 1.5 :raised)
        (set-source-rgb cr dark)
        (cairo:move-to cr (* height 1/3) mid-y)
        (cairo:rel-line-to cr (* height 1/3) (* height -1/4))
        (cairo:rel-line-to cr 0 (* height 1/2))
        (cairo:fill-path cr)
        ;; Draw track (sliding area)
        (set-source-rgb cr track-color)
        (cairo:rectangle cr height 0 track-w height)
        (cairo:fill-path cr)
        (draw-border cr height 0 track-w height bg 1.5 :sunken)
        ;; Draw right-button
        (set-source-rgb cr bg)
        (cairo:rectangle cr (+ height track-w) 0 height height)
        (cairo:fill-path cr)
        (draw-border cr (+ height track-w) 0 height height bg 1.5 :raised)
        (set-source-rgb cr dark)
        (cairo:move-to cr (+ width (- height) (* height 2/3)) mid-y)
        (cairo:rel-line-to cr (* height -1/3) (* height -1/4))
        (cairo:rel-line-to cr 0 (* height 1/2))
        (cairo:fill-path cr)
        ;; Draw thumb (slider)
        (set-source-rgb cr light)
        (cairo:rectangle cr thumb-x 2.5 thumb-w (- height 4))
        (cairo:fill-path cr)
        (draw-border cr thumb-x 2.5 thumb-w (- height 4) light 1.5 :raised)))))

(defmethod on-event :before ((hs hscrollbar) (e button-press-event))
  (with-slots (x button) e
    (with-slots (page step current thumb-grabbed thumb-grab-x height) hs
      (case button
        (1
         (let ((thumb-x (thumb-x hs))
               (thumb-w (thumb-width hs))
               (track-w (track-width hs)))
           (cond
             ((< x height)
              (set-current hs (- current step)))
             ((< (+ track-w height) x)
              (set-current hs (+ current step)))
             ((and (<= thumb-x x) (< x (+ thumb-x thumb-w)))
              (setf thumb-grabbed t
                    thumb-grab-x (- x thumb-x)))
             ((< x thumb-x)
              (set-current hs (- current (- page step))))
             (t
              (set-current hs (+ current (- page step)))))))
        (4 (set-current hs (- current step)))
        (5 (set-current hs (+ current step)))))))

(defmethod on-event :before ((hs hscrollbar) (e button-release-event))
  (with-slots (x button) e
    (with-slots (thumb-grabbed) hs
      (when (= button 1)
        (setf thumb-grabbed nil)))))

(defmethod on-event :before ((hs hscrollbar) (e motion-notify-event))
  (with-slots (x state) e
    (with-slots (page step current thumb-grabbed thumb-grab-x height) hs
      (when thumb-grabbed
        (set-current hs (x-to-current hs (- x thumb-grab-x)))))))

(defmethod hscrollbar-bind ((hs hscrollbar) (client hscrollable))
  (flet
      ((update ()
         (set-max hs (base-width client))
         (set-page hs (get-width client))
         (set-step hs (/ (get-width client) 30))))
    (update)
    (with-signal client :base-width-changed (update))
    (with-signal client :resized (update))
    (with-signal client :x-scroll-changed
      (set-current hs (x-scroll client)))
    (with-signal hs :value-changed
      (with-slots (current) hs
        (set-x-scroll client current)))))


(defclass vscrollbar (scrollbar)
  ((thumb-grabbed :initform nil)
   (thumb-grab-y :initform 0)))

(defmethod initialize-instance :around
    ((vs vscrollbar)
     &rest args
     &key (color (get-prop-value :ui.button.text-color))
       (event-flags '(:structure-notify-mask
                      :exposure-mask
                      :enter-window-mask
                      :leave-window-mask
                      :focus-change-mask
                      :key-press-mask
                      :key-release-mask
                      :button-press-mask
                      :button-release-mask
                      :button1-motion-mask)))

  (setf (getf args :color) color
        (getf args :event-flags) event-flags)
  (apply #'call-next-method vs args))

(defmethod track-height ((vs vscrollbar))
  (with-slots (width height) vs
    (- height (* 2 width))))

(defmethod thumb-height ((vs vscrollbar))
  (with-slots (min max page) vs
    (let* ((track-h (track-height vs))
           (range (max 1 (- max min))))
      (max 5 (min (* track-h (/ page range)) track-h)))))

(defmethod thumb-y ((vs vscrollbar))
  (with-slots (min max page current width) vs
    (let* ((track-h (track-height vs))
           (range (max 1 (- max min)))
           (thumb-h (thumb-height vs)))
      (+ width
         (* (- track-h thumb-h) (/ (- current min) (max 1 (- range page))))))))

(defmethod y-to-current ((vs vscrollbar) y)
  (with-slots (min max page width) vs
    (let* ((track-h (track-height vs))
           (range (max 1 (- max min)))
           (thumb-h (thumb-height vs)))
      (round (+ min
                (* (- range page) (/ (- y width)
                                     (max 1 (- track-h thumb-h)))))))))

(defmethod draw ((vs vscrollbar))
  (with-slots (min max current page step width height (bg background)) vs
    (let* ((track-h (track-height vs))
           (thumb-h (thumb-height vs))
           (thumb-y (thumb-y vs))
           (mid-x (+ 0.5 (/ width 2)))
           (light (rgb-adjust-lumi bg 1.1))
           (track-color (rgb-adjust-lumi bg 0.9))
           (dark (rgb-adjust-lumi bg 0.3)))
      (with-cairo (cr vs)
        ;; Draw up-button
        (set-source-rgb cr bg)
        (cairo:rectangle cr 0 0 width width)
        (cairo:fill-path cr)
        (draw-border cr 0 0 width width bg 1.5 :raised)
        (set-source-rgb cr dark)
        (cairo:move-to cr mid-x (* width 1/3))
        (cairo:rel-line-to cr (* width -1/4) (* width 1/3))
        (cairo:rel-line-to cr (* width 1/2) 0)
        (cairo:fill-path cr)
        ;; Draw track (sliding area)
        (set-source-rgb cr track-color)
        (cairo:rectangle cr 0 width width track-h)
        (cairo:fill-path cr)
        (draw-border cr 0 width width track-h bg 1.5 :sunken)
        ;; Draw down-button
        (set-source-rgb cr bg)
        (cairo:rectangle cr 0 (+ width track-h) width width)
        (cairo:fill-path cr)
        (draw-border cr 0 (+ width track-h) width width bg 1.5 :raised)
        (set-source-rgb cr dark)
        (cairo:move-to cr mid-x (+ height (- width) (* width 2/3)))
        (cairo:rel-line-to cr (* width -1/4) (* width -1/3))
        (cairo:rel-line-to cr (* width 1/2) 0)
        (cairo:fill-path cr)
        ;; Draw thumb (slider)
        (set-source-rgb cr light)
        (cairo:rectangle cr 2.5 thumb-y (- width 4) thumb-h)
        (cairo:fill-path cr)
        (draw-border cr 2.5 thumb-y (- width 4) thumb-h light 1.5 :raised)))))

(defmethod on-event :before ((vs vscrollbar) (e button-press-event))
  (with-slots (y button) e
    (with-slots (page step current thumb-grabbed thumb-grab-y width) vs
      (case button
        (1
         (let ((thumb-y (thumb-y vs))
               (thumb-h (thumb-height vs))
               (track-h (track-height vs)))
           (cond
             ((< y width)
              (set-current vs (- current step)))
             ((< (+ track-h width) y)
              (set-current vs (+ current step)))
             ((and (<= thumb-y y) (< y (+ thumb-y thumb-h)))
              (setf thumb-grabbed t
                    thumb-grab-y (- y thumb-y)))
             ((< y thumb-y)
              (set-current vs (- current (- page step))))
             (t
              (set-current vs (+ current (- page step)))))))
        (4 (set-current vs (- current step)))
        (5 (set-current vs (+ current step)))))))

(defmethod on-event :before ((vs vscrollbar) (e button-release-event))
  (with-slots (y button) e
    (with-slots (thumb-grabbed) vs
      (when (= button 1)
         (setf thumb-grabbed nil)))))

(defmethod on-event :before ((vs vscrollbar) (e motion-notify-event))
  (with-slots (y state) e
    (with-slots (page step current thumb-grabbed thumb-grab-y width) vs
      (when thumb-grabbed
        (set-current vs (y-to-current vs (- y thumb-grab-y)))))))

(defmethod vscrollbar-bind ((vs vscrollbar) (client vscrollable))
  (flet
      ((update ()
         (set-max vs (base-height client))
         (set-page vs (get-height client))
         (set-step vs (/ (get-height client) 30))))
    (update)
    (with-signal client :base-height-changed (update))
    (with-signal client :resized (update))
    (with-signal client :y-scroll-changed
      (set-current vs (y-scroll client)))
    (with-signal vs :value-changed
      (with-slots (current) vs
        (set-y-scroll client current)))))
