;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Not yet implemented:
;; - major/minor ticks and labels at specified values

(defparameter *slider-size* 16)

(defclass slider (kbd-receiver)
  ((range :initform (make-instance 'range) :initarg :range :reader get-range)
   (reversed :initform nil :initarg :reversed :reader get-reversed)
   (taper :initform :linear :initarg :taper :reader get-taper)
   (padding :initarg :padding :accessor get-padding)))

(defmethod initialize-instance :around
    ((s slider)
     &rest args
     &key (padding 2) (buffered t) event-flags)

  (let ((evf (union event-flags '(:button-press-mask
                                  :button1-motion-mask))))

    (setf (getf args :padding) padding
          (getf args :buffered) buffered
          (getf args :event-flags) evf)
    (apply #'call-next-method s args)))

(defmethod slider-get-pos ((s slider) track-length)
  (with-slots (range reversed taper) s
    (with-slots (min max page current) range
      (let* ((frac0 (if (= min (- max page))
                        0.0
                        (if (eq taper :logarithmic)
                            (/ (- (log current) (log min))
                               (- (log (- max page)) (log min)))
                            (/ (- current min) (- max page min)))))
             (frac (if reversed (- 1.0 frac0) frac0)))
        (round (* track-length frac))))))

(defmethod slider-get-current ((s slider) pos track-length)
  (with-slots (range reversed taper) s
    (with-slots (min max page step) range
      (let* ((frac0 (if (= track-length 0)
                        0.0
                        (/ pos track-length)))
             (frac (if reversed (- 1.0 frac0) frac0))
             (v (if (eq taper :logarithmic)
                    (exp (+ (log min) (* (- (log (- max page)) (log min)) frac)))
                    (+ min (* (- max page min) frac)))))
        (if (integerp step) (round v) v)))))

(defmethod focus-changed-hook ((s slider))
  (redraw s))

(defmethod on-event ((s slider) (ev key-press-event))
  (with-slots (state (kc keycode) (ksym keysym) text) ev
    (with-slots (range reversed) s
      (with-slots (min max page step current) range
        (let ((n (if reversed (- step) step))
              (p (if reversed (- page) page)))
          (cond ((or (eq ksym :left) (eq ksym :up))
                 (set-range-current range (- current n))
                 t)
                ((or (eq ksym :right) (eq ksym :down))
                 (set-range-current range (+ current n))
                 t)
                ((eq ksym :page-up)
                 (set-range-current range (- current p))
                 t)
                ((eq ksym :page-down)
                 (set-range-current range (+ current p))
                 t)
                ((eq ksym :home)
                 (set-range-current range (if reversed max min))
                 t)
                ((eq ksym :end)
                 (set-range-current range (if reversed min max))
                 t)
                (t nil)))))))

(defclass hslider (slider canvas active-settable)
  ((thumb-grab-x :initform 0)))

(defmethod initialize-instance :after
    ((hs hslider) &key range padding)

  (set-base-size hs (+ (* 2 padding) (* 5 *slider-size*))
                 (+ (* 2 padding) (* 2 *slider-size*)))

  (when range ;; N.B.: invoked only for externally supplied range!
    (with-signal range :value-changed
      (redraw hs))))

(defmethod track-width ((hs hslider))
  (with-slots (width padding) hs
    (- width *slider-size* (* 2 padding))))

(defmethod draw ((hs hslider))
  (with-slots (range width height padding (bg background)) hs
    (let* ((halfsize (/ *slider-size* 2))
           (track-w (track-width hs))
           (thumb-x (slider-get-pos hs track-w))
           (light (rgb-adjust-lumi bg 1.1))
           (trk-color (rgb-adjust-lumi bg 0.9))
           (tick-color (rgb-adjust-lumi bg 0.7)))
      (with-cairo (cr hs)
        ;; Draw background
        (set-source-rgb cr bg)
        (cairo:paint cr)
        ;; Draw track (sliding area)
        (draw-border cr (+ halfsize padding 0.5) (+ *slider-size* padding -1.5)
                     track-w 3 trk-color 1.5 :sunken)
        ;; Draw thumb (slider)
        (set-source-rgb cr light)
        (cairo:rectangle cr (+ thumb-x padding) padding
                         *slider-size* (* 2 *slider-size*))
        (cairo:fill-path cr)
        (draw-border cr (+ thumb-x padding) padding
                     *slider-size* (* 2 *slider-size*)
                     light 1.5 :raised)
        (set-source-rgb cr tick-color)
        (cairo:move-to cr (+ thumb-x padding halfsize -0.5) (+ padding 3))
        (cairo:rel-line-to cr 0 (- (* 2 *slider-size*) 7.5))
        (cairo:set-line-width cr 1.5)
        (cairo:stroke-path cr)))
    ;; Draw focus indicator
    (when (has-kbd-focus hs)
      (with-cairo (cr hs)
        (draw-focus-indicator cr 0 0 width height)))))

(defmethod on-event ((hs hslider) (e button-press-event))
  (with-slots (x button) e
    (with-slots (range reversed thumb-grab-x height) hs
      (with-slots (step current) range
        (let ((thumb-x (slider-get-pos hs (track-width hs)))
              (s (if reversed (- step) step)))
          (case button
            (1
             (when (and (<= thumb-x x) (< x (+ thumb-x *slider-size*)))
               (setf thumb-grab-x (- x thumb-x))))
            (4 (set-range-current range (- current s)))
            (5 (set-range-current range (+ current s))))
          (redraw hs))))))

(defmethod on-event ((hs hslider) (e motion-notify-event))
  (with-slots (x state) e
    (with-slots (range thumb-grab-x) hs
      (set-range-current range (slider-get-current hs (- x thumb-grab-x)
                                                   (track-width hs)))))
  (redraw hs))


(defclass vslider (slider canvas active-settable)
  ((padding :initarg :padding :accessor slider-padding)
   (thumb-grab-y :initform 0)))

(defmethod initialize-instance :after
    ((vs vslider) &key range padding)

  (set-base-size vs (+ (* 2 padding) (* 2 *slider-size*))
                 (+ (* 2 padding) (* 5 *slider-size*)))

  (when range ;; N.B.: invoked only for externally supplied range!
    (with-signal range :value-changed
      (redraw vs))))

(defmethod track-height ((vs vslider))
  (with-slots (height padding) vs
    (- height *slider-size* (* 2 padding))))

(defmethod draw ((vs vslider))
  (with-slots (range width height padding (bg background)) vs
    (let* ((halfsize (/ *slider-size* 2))
           (track-h (track-height vs))
           (thumb-y (slider-get-pos vs track-h))
           (light (rgb-adjust-lumi bg 1.1))
           (trk-color (rgb-adjust-lumi bg 0.9))
           (tick-color (rgb-adjust-lumi bg 0.7)))
      (with-cairo (cr vs)
        ;; Draw background
        (set-source-rgb cr bg)
        (cairo:paint cr)
        ;; Draw track (sliding area)
        (draw-border cr (+ *slider-size* padding -1.5) (+ halfsize padding 0.5)
                     3 track-h trk-color 1.5 :sunken)
        ;; Draw thumb (slider)
        (set-source-rgb cr light)
        (cairo:rectangle cr padding (+ thumb-y padding)
                         (* 2 *slider-size*) *slider-size*)
        (cairo:fill-path cr)
        (draw-border cr padding (+ thumb-y padding)
                     (* 2 *slider-size*) *slider-size*
                     light 1.5 :raised)
        (set-source-rgb cr tick-color)
        (cairo:move-to cr (+ padding 3) (+ thumb-y padding halfsize -0.5))
        (cairo:rel-line-to cr (- (* 2 *slider-size*) 7.5) 0)
        (cairo:set-line-width cr 1.5)
        (cairo:stroke-path cr)))
    ;; Draw focus indicator
    (when (has-kbd-focus vs)
      (with-cairo (cr vs)
        (draw-focus-indicator cr 0 0 width height)))))


(defmethod on-event ((vs vslider) (e button-press-event))
  (with-slots (y button) e
    (with-slots (range reversed thumb-grab-y width) vs
      (with-slots (step current) range
        (let ((thumb-y (slider-get-pos vs (track-height vs)))
              (s (if reversed (- step) step)))
          (case button
            (1
             (when (and (<= thumb-y y) (< y (+ thumb-y *slider-size*)))
               (setf thumb-grab-y (- y thumb-y))))
            (4 (set-range-current range (- current s)))
            (5 (set-range-current range (+ current s))))
          (redraw vs))))))

(defmethod on-event ((vs vslider) (e motion-notify-event))
  (with-slots (y state) e
    (with-slots (range thumb-grab-y) vs
      (set-range-current range (slider-get-current vs (- y thumb-grab-y)
                                                   (track-height vs)))))
  (redraw vs))
