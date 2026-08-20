;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defvar *scrollbar-button-initial-delay* 2/3)
(defvar *scrollbar-button-repeat-delay* 1/10)

(defclass scrollbar-timer-source (base:timer-source)
  ((owner :initarg :owner)
   (delta :initarg :delta)))

(defmethod base:handle-timer ((sb-ts-src scrollbar-timer-source))
  (with-slots (owner delta) sb-ts-src
    (with-slots (range) owner
      (with-slots (current) range
        (set-range-current range (+ current delta))
        (redraw owner)
        (+ (base:timer-source-deadline sb-ts-src)
           (base:s->tsdiff *scrollbar-button-repeat-delay*))))))


(defclass scrollbar (canvas)
  ((range :initform (make-instance 'range) :initarg :range :reader get-range)
   (reversed :initform nil :initarg :reversed :reader get-reversed)
   (thumb-grab-pos :initform nil)
   (timer :initform nil)))

(defmethod initialize-instance :around
    ((sb scrollbar)
     &rest args
     &key (color (get-prop-value :ui.button.text-color))
       event-flags)

  (let ((evf (union event-flags '(:button-press-mask
                                  :button-release-mask
                                  :button1-motion-mask))))
    (setf (getf args :color) color
          (getf args :event-flags) evf)
    (apply #'call-next-method sb args)))

(defmethod initialize-instance :after
    ((sb scrollbar) &key range)

  (when range ;; N.B.: invoked only for externally supplied range!
    (with-signal range :value-changed
      (redraw sb))))

(defmethod activate-timer ((sb scrollbar) delta)
  (with-slots (timer) sb
    (when timer
      (error "Timer already active"))
    (setf timer
          (make-instance
           'scrollbar-timer-source
           :deadline (+ (base:now)
                        (base:s->tsdiff *scrollbar-button-initial-delay*))
           :owner sb :delta delta))
    (add-event-source timer)))

(defmethod deactivate-timer ((sb scrollbar))
  (with-slots (timer) sb
    (when timer
      (remove-event-source timer)
      (setf timer nil))))

(defmethod on-event ((sb scrollbar) (e button-release-event))
  (with-slots (x button) e
    (with-slots (thumb-grab-pos) sb
      (setf thumb-grab-pos nil)
      (when (= button 1)
        (deactivate-timer sb)))))

(defmethod on-event :before ((sb scrollbar) (e destroy-notify-event))
  (with-slots (timer) sb
    (when timer
      (remove-event-source timer))))


(defclass hscrollbar (scrollbar)
  ())

(defmethod track-width ((hs hscrollbar))
  (with-slots (width height) hs
    (- width (* 2 height))))

(defmethod thumb-width ((hs hscrollbar))
  (with-slots (range) hs
    (with-slots (min max page) range
      (let* ((track-w (track-width hs))
             (delta (- max min)))
        (if (= delta 0)
            5
            (base:clamp 5 (* track-w (/ page delta)) track-w))))))

(defmethod thumb-x ((hs hscrollbar))
  (with-slots (range reversed height) hs
    (with-slots (min max page current) range
      (let* ((delta (- max min page))
             (thumb-w (thumb-width hs))
             (track-w (- (track-width hs) thumb-w))
             (frac0 (if (= delta 0)
                        0.0
                        (/ (- current min) delta)))
             (frac (if reversed (- 1.0 frac0) frac0)))
        (round (+ height (* track-w frac)))))))

(defmethod x-to-current ((hs hscrollbar) x)
  (with-slots (range reversed height) hs
    (with-slots (min max page) range
      (let* ((delta (- max min page))
             (thumb-w (thumb-width hs))
             (track-w (- (track-width hs) thumb-w))
             (frac0 (if (= track-w 0)
                        0.0
                        (/ x track-w)))
             (frac (if reversed (- 1.0 frac0) frac0)))
        (round (+ min (* delta frac)))))))

(defmethod draw ((hs hscrollbar))
  (with-slots (range width height (bg background)) hs
    (with-slots (min max page step current) range
      (let* ((track-w (track-width hs))
             (thumb-w (thumb-width hs))
             (thumb-x (thumb-x hs))
             (light (rgb-adjust-lumi bg 1.1))
             (track-color (rgb-adjust-lumi bg 0.9))
             (dark (rgb-adjust-lumi bg 0.3)))
        (with-cairo (cr hs)
          ;; Draw track (sliding area)
          (set-source-rgb cr track-color)
          (cairo:rectangle cr 0 0 width height)
          (cairo:fill-path cr)
          (draw-border cr 0 0 width height bg 1.5 :sunken)
          ;; Draw left-button
          (set-source-rgb cr bg)
          (cairo:rectangle cr 0 0 height height)
          (cairo:fill-path cr)
          (draw-border cr 0 0 height height bg 1.5 :raised)
          (draw-figure cr 0 0 height height dark :arrow-left)
          ;; Draw right-button
          (set-source-rgb cr bg)
          (cairo:rectangle cr (+ height track-w) 0 height height)
          (cairo:fill-path cr)
          (draw-border cr (+ height track-w) 0 height height bg 1.5 :raised)
          (draw-figure cr (+ height track-w) 0 height height dark :arrow-right)
          ;; Draw thumb (slider)
          (set-source-rgb cr light)
          (cairo:rectangle cr thumb-x 1.5 thumb-w (- height 2))
          (cairo:fill-path cr)
          (draw-border cr thumb-x 1.5 thumb-w (- height 2) bg 1.5 :raised))))))

(defmethod on-event ((hs hscrollbar) (e button-press-event))
  (with-slots (x button) e
    (with-slots (range reversed thumb-grab-pos height) hs
      (with-slots (page step current) range
        (let ((s (if reversed (- step) step)))
          (case button
            (1
             (let ((thumb-x (thumb-x hs))
                   (thumb-w (thumb-width hs))
                   (track-w (track-width hs)))
               (cond
                 ((< x height)
                  (activate-timer hs (- s))
                  (set-range-current range (- current s)))
                 ((< (+ track-w height) x)
                  (activate-timer hs s)
                  (set-range-current range (+ current s)))
                 ((and (<= thumb-x x) (< x (+ thumb-x thumb-w)))
                  (setf thumb-grab-pos (- x thumb-x)))
                 ((< x thumb-x)
                  (set-range-current range (- current (max 0 (- page s)))))
                 (t
                  (set-range-current range (+ current (max 0 (- page s))))))))
            (4 (set-range-current range (- current s)))
            (5 (set-range-current range (+ current s))))
          (redraw hs))))))

(defmethod on-event ((hs hscrollbar) (e motion-notify-event))
  (with-slots (x state) e
    (with-slots (range thumb-grab-pos height) hs
      (when thumb-grab-pos
        (set-range-current range (x-to-current hs (- x thumb-grab-pos height))))))
  (redraw hs))

(defmethod hscrollbar-bind ((hs hscrollbar) client)
  (error "hscrollbar-bind: client is not hscrollable: ~s" client))

(defmethod hscrollbar-bind ((hs hscrollbar) (client hscrollable))
  (flet
      ((update ()
         (with-slots (range) hs
           (set-range-max range (base-width client))
           (set-range-page range (get-width client))
           (set-range-step range (/ (get-width client) 30)))
         (redraw hs)))
    (update)
    (with-signal client :base-width-changed (update))
    (with-signal client :resized (update))
    (with-signal client :x-scroll-changed
      (with-slots (range) hs
        (set-range-min range (min 0 (x-scroll client)))
        (set-range-current range (x-scroll client)))
      (redraw hs))
    (with-slots (range) hs
      (with-signal range :value-changed
        (with-slots (current) range
          (set-x-scroll client current))))))


(defclass vscrollbar (scrollbar)
  ())

(defmethod track-height ((vs vscrollbar))
  (with-slots (width height) vs
    (- height (* 2 width))))

(defmethod thumb-height ((vs vscrollbar))
  (with-slots (range) vs
    (with-slots (min max page) range
      (let* ((track-h (track-height vs))
             (delta (- max min)))
        (if (= delta 0)
            5
            (base:clamp 5 (* track-h (/ page delta)) track-h))))))

(defmethod thumb-y ((vs vscrollbar))
  (with-slots (range reversed width) vs
    (with-slots (min max page current) range
      (let* ((delta (- max min page))
             (thumb-h (thumb-height vs))
             (track-h (- (track-height vs) thumb-h))
             (frac0 (if (= delta 0)
                        0.0
                        (/ (- current min) delta)))
             (frac (if reversed (- 1.0 frac0) frac0)))
        (round (+ width (* track-h frac)))))))

(defmethod y-to-current ((vs vscrollbar) y)
  (with-slots (range reversed width) vs
    (with-slots (min max page) range
      (let* ((delta (- max min page))
             (thumb-h (thumb-height vs))
             (track-h (- (track-height vs) thumb-h))
             (frac0 (if (= track-h 0)
                        0.0
                        (/ y track-h)))
             (frac (if reversed (- 1.0 frac0) frac0)))
        (round (+ min (* delta frac)))))))

(defmethod draw ((vs vscrollbar))
  (with-slots (range width height (bg background)) vs
    (with-slots (min max page step current) range
      (let* ((track-h (track-height vs))
             (thumb-h (thumb-height vs))
             (thumb-y (thumb-y vs))
             (light (rgb-adjust-lumi bg 1.1))
             (track-color (rgb-adjust-lumi bg 0.9))
             (dark (rgb-adjust-lumi bg 0.3)))
        (with-cairo (cr vs)
          ;; Draw track (sliding area)
          (set-source-rgb cr track-color)
          (cairo:rectangle cr 0 0 width height)
          (cairo:fill-path cr)
          (draw-border cr 0 0 width height bg 1.5 :sunken)
          ;; Draw up-button
          (set-source-rgb cr bg)
          (cairo:rectangle cr 0 0 width width)
          (cairo:fill-path cr)
          (draw-border cr 0 0 width width bg 1.5 :raised)
          (draw-figure cr 0 0 width width dark :arrow-up)
          ;; Draw down-button
          (set-source-rgb cr bg)
          (cairo:rectangle cr 0 (+ width track-h) width width)
          (cairo:fill-path cr)
          (draw-border cr 0 (+ width track-h) width width bg 1.5 :raised)
          (draw-figure cr 0 (+ width track-h) width width dark :arrow-down)
          ;; Draw thumb (slider)
          (set-source-rgb cr light)
          (cairo:rectangle cr 1.5 thumb-y (- width 2) thumb-h)
          (cairo:fill-path cr)
          (draw-border cr 1.5 thumb-y (- width 2) thumb-h bg 1.5 :raised))))))

(defmethod on-event ((vs vscrollbar) (e button-press-event))
  (with-slots (y button) e
    (with-slots (range reversed thumb-grab-pos width) vs
      (with-slots (page step current) range
        (let ((s (if reversed (- step) step)))
          (case button
            (1
             (let ((thumb-y (thumb-y vs))
                   (thumb-h (thumb-height vs))
                   (track-h (track-height vs)))
               (cond
                 ((< y width)
                  (activate-timer vs (- s))
                  (set-range-current range (- current s)))
                 ((< (+ track-h width) y)
                  (activate-timer vs s)
                  (set-range-current range (+ current s)))
                 ((and (<= thumb-y y) (< y (+ thumb-y thumb-h)))
                  (setf thumb-grab-pos (- y thumb-y)))
                 ((< y thumb-y)
                  (set-range-current range (- current (max 0 (- page s)))))
                 (t
                  (set-range-current range (+ current (max 0 (- page s))))))))
            (4 (set-range-current range (- current s)))
            (5 (set-range-current range (+ current s))))
          (redraw vs))))))

(defmethod on-event ((vs vscrollbar) (e motion-notify-event))
  (with-slots (y state) e
    (with-slots (range thumb-grab-pos width) vs
      (when thumb-grab-pos
        (set-range-current range (y-to-current vs (- y thumb-grab-pos width))))))
  (redraw vs))

(defmethod vscrollbar-bind ((vs vscrollbar) client)
  (error "vscrollbar-bind: client is not vscrollable: ~s" client))

(defmethod vscrollbar-bind ((vs vscrollbar) (client vscrollable))
  (flet
      ((update ()
         (with-slots (range) vs
           (set-range-max range (base-height client))
           (set-range-page range (get-height client))
           (set-range-step range (/ (get-height client) 30)))
         (redraw vs)))
    (update)
    (with-signal client :base-height-changed (update))
    (with-signal client :resized (update))
    (with-signal client :y-scroll-changed
      (with-slots (range) vs
        (set-range-min range (min 0 (y-scroll client)))
        (set-range-current range (y-scroll client)))
      (redraw vs))
    (with-slots (range) vs
      (with-signal range :value-changed
        (with-slots (current) range
          (set-y-scroll client current))))))
