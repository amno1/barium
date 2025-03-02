;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Not yet implemented:
;; - major/minor ticks and labels at specified values

(defparameter *slider-size* 16)

(defclass slider ()
  ((range :initform (make-instance 'range) :initarg :range :reader slider-range)
   (reversed :initform nil :initarg :reversed :reader slider-reversed)
   (taper :initform :linear :initarg :taper :reader slider-taper)))

(defmethod slider-get-pos ((s slider) track-length)
  (with-slots (range reversed taper) s
    (with-slots (min max current) range
      (let* ((frac0 (if (= min max)
                        0.0
                        (if (eq taper :logarithmic)
                            (/ (- (log current) (log min))
                               (- (log max) (log min)))
                            (/ (- current min) (- max min)))))
             (frac (if reversed (- 1.0 frac0) frac0)))
        (round (* track-length frac))))))

(defmethod slider-get-current ((s slider) pos track-length)
  (with-slots (range reversed taper) s
    (with-slots (min max) range
      (let* ((frac0 (if (= track-length 0)
                        0.0
                        (/ pos track-length)))
             (frac (if reversed (- 1.0 frac0) frac0)))
        (if (eq taper :logarithmic)
            (round (exp (+ (log min) (* (- (log max) (log min)) frac))))
            (round (+ min (* (- max min) frac))))))))

(defclass hslider (slider canvas)
  ((thumb-grab-x :initform 0)))

(defmethod initialize-instance :around
    ((hs hslider)
     &rest args
     &key event-flags)

  (let ((evf (union event-flags '(:button-press-mask
                                  :button1-motion-mask))))
    (setf (getf args :event-flags) evf)
    (apply #'call-next-method hs args)))

(defmethod initialize-instance :after
    ((hs hslider) &key range)

  (setf (base-height hs) (* 2 *slider-size*)
        (base-width hs) (* 5 *slider-size*))

  (when range ;; N.B.: invoked only for externally supplied range!
    (with-signal range :value-changed
      (redraw hs))))

(defmethod track-width ((hs hslider))
  (with-slots (width) hs
    (- width *slider-size*)))

(defmethod draw ((hs hslider))
  (with-slots (range width height (bg background)) hs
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
        (draw-border cr halfsize (- *slider-size* 1.5) track-w 3
                     trk-color 1.5 :sunken)
        ;; Draw thumb (slider)
        (set-source-rgb cr light)
        (cairo:rectangle cr thumb-x 0 *slider-size* (* 2 *slider-size*))
        (cairo:fill-path cr)
        (draw-border cr thumb-x 0 *slider-size* (* 2 *slider-size*)
                     light 1.5 :raised)
        (set-source-rgb cr tick-color)
        (cairo:move-to cr (+ thumb-x halfsize -0.5) 3)
        (cairo:rel-line-to cr 0 (- (* 2 *slider-size*) 7.5))
        (cairo:set-line-width cr 1.5)
        (cairo:stroke-path cr)))))

(defmethod on-event :before ((hs hslider) (e button-press-event))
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

(defmethod on-event :before ((hs hslider) (e motion-notify-event))
  (with-slots (x state) e
    (with-slots (range thumb-grab-x) hs
      (set-range-current range (slider-get-current hs (- x thumb-grab-x)
                                                   (track-width hs)))))
  (redraw hs))


(defclass vslider (slider canvas)
  ((thumb-grab-y :initform 0)))

(defmethod initialize-instance :around
    ((vs vslider)
     &rest args
     &key event-flags)

  (let ((evf (union event-flags '(:button-press-mask
                                  :button1-motion-mask))))
    (setf (getf args :event-flags) evf)
    (apply #'call-next-method vs args)))

(defmethod initialize-instance :after
    ((vs vslider) &key range)

  (setf (base-width vs) (* 2 *slider-size*)
        (base-height vs) (* 5 *slider-size*))

  (when range ;; N.B.: invoked only for externally supplied range!
    (with-signal range :value-changed
      (redraw vs))))

(defmethod track-height ((vs vslider))
  (with-slots (height) vs
    (- height *slider-size*)))

(defmethod draw ((vs vslider))
  (with-slots (range width height (bg background)) vs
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
        (draw-border cr (- *slider-size* 1.5) halfsize 3 track-h
                     trk-color 1.5 :sunken)
        ;; Draw thumb (slider)
        (set-source-rgb cr light)
        (cairo:rectangle cr 0 thumb-y (* 2 *slider-size*) *slider-size*)
        (cairo:fill-path cr)
        (draw-border cr 0 thumb-y (* 2 *slider-size*) *slider-size*
                     light 1.5 :raised)
        (set-source-rgb cr tick-color)
        (cairo:move-to cr 3 (+ thumb-y halfsize -0.5))
        (cairo:rel-line-to cr (- (* 2 *slider-size*) 7.5) 0)
        (cairo:set-line-width cr 1.5)
        (cairo:stroke-path cr)))))

(defmethod on-event :before ((vs vslider) (e button-press-event))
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

(defmethod on-event :before ((vs vslider) (e motion-notify-event))
  (with-slots (y state) e
    (with-slots (range thumb-grab-y) vs
      (set-range-current range (slider-get-current vs (- y thumb-grab-y)
                                                   (track-height vs)))))
  (redraw vs))
