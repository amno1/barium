;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass button (label kbd-receiver)
  ((image :initform nil :initarg :image :accessor button-image)
   (image-scale :initform 1.0 :initarg :image-scale :accessor button-image-scale)
   (focus-mouse :initform nil :accessor button-focus-mouse)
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
     &key (font (get-prop-value :ui.button.font))
       (color (get-prop-value :ui.button.text-color))
       (text "button") (padding 5) (x-align :center) (y-align :center)
       event-flags)

  (let ((evf (union event-flags '(:enter-window-mask
                                  :leave-window-mask
                                  :focus-change-mask
                                  :key-press-mask
                                  :key-release-mask
                                  :button-press-mask
                                  :button-release-mask))))

    (setf (getf args :font) font
          (getf args :color) color
          (getf args :text) text
          (getf args :padding) padding
          (getf args :x-align) x-align
          (getf args :y-align) y-align
          (getf args :event-flags) evf)
    (apply #'call-next-method b args)))

(defmethod update-base-size ((b button))
  (with-slots (image image-scale padding) b
    (if image
      (let ((width (* (get-width image) image-scale))
            (height (* (get-height image) image-scale)))
        (setf (base-width b) (truncate (max 1 (+ (* 2 padding) width)))
              (base-height b) (truncate (max 1 (+ (* 2 padding) height)))))
      (call-next-method))))

(defmethod draw ((b button))
  (with-slots (font text image image-scale padding
               width height x-align y-align
               focus-mouse focus-key depressed key-depressed) b
    (let* ((highlight (or focus-mouse depressed))
           (impressed (or (and focus-mouse depressed) key-depressed))
           (area-color (if highlight
                           (rgb-adjust-lumi (widget-background b) 1.1)
                           (widget-background b)))
           (relief (if impressed :sunken :raised)))
      (with-cairo (cr b)
        ;; Clear background & draw border
        (set-source-rgb cr area-color)
        (cairo:paint cr)
        (draw-border cr 0 0 width height (widget-background b) 1.5 relief))
      (if image
          ;; Paint image
          (with-cairo (cr b)
            (let ((offset (if impressed (+ padding 1) padding)))
              (cairo:scale cr image-scale image-scale)
              (cairo:set-source-surface cr (get-surface image)
                                        (/ offset image-scale)
                                        (/ offset image-scale))
              (cairo:paint cr)))
          ;; Else render text
          (with-cairo (cr b)
            (select-font cr font)
            (let* ((fex (cairo:font-extents cr))
                   (tex (cairo:text-extents cr text))
                   (offset (if impressed 1 0))
                   (text-x (+ (text-x width tex x-align padding) offset))
                   (text-y (+ (text-y height fex tex y-align padding) offset)))
              (cairo:move-to cr text-x text-y)
              (set-source-rgb cr (label-color b))
              (cairo:show-text cr text))))
      ;; Draw focus indicator
      (with-cairo (cr b)
        (when focus-key
          (let ((offset (if impressed 2.0 3.0)))
            (draw-focus-indicator cr 1.0 1.0 (- width offset) (- height offset))))))))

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
    (when (and (button-depressed b) (= 1 button))
      (setf (button-depressed b) nil)
      (redraw b)
      (when (button-focus-mouse b)
        (emit b :clicked)))))

(defmethod on-event :before ((b button) (e key-press-event))
  (with-slots (state keysym) e
    (when (and (null state) (or (eq :space keysym) (eq :return keysym)))
      (setf (button-key-depressed b) t)
      (redraw b))))

(defmethod on-event :before ((b button) (e key-release-event))
  (with-slots (state keysym) e
    (when (and (button-key-depressed b)
               (null state) (or (eq :space keysym) (eq :return keysym)))
      (setf (button-key-depressed b) nil)
      (redraw b)
      (emit b :clicked))))
