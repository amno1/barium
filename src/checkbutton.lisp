;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; A checkbutton with one of three styles:
;;   :toggle  - small toggle button (default)
;;   :check   - box with check mark (NYI)
;;   :tick    - box with tick mark  (NYI)

(defclass checkbutton (label kbd-receiver)
  ((style :initform :check :initarg :style :accessor checkbutton-style)
   (mark-color :initform #x6b8e23 :initarg :mark-color :accessor checkbutton-mark-color)
   (focus-mouse :initform nil :accessor checkbutton-focus-mouse)
   (focus-key :initform nil :accessor checkbutton-focus-key)
   (checked :initform nil :initarg :checked :accessor checkbutton-checked)))

(defmethod print-slots :after ((b checkbutton) stream)
  (with-slots (focus-mouse focus-key) b
    (format stream " FOCUS-MOUSE=~A FOCUS-KEY=~A"
            focus-mouse focus-key)))

(defmethod initialize-instance :around
    ((b checkbutton)
     &rest args
     &key (font (get-prop-value :ui.button.font))
       (color (get-prop-value :ui.button.text-color))
       (text "checkbutton") (padding 2) (x-align :left) (y-align :center)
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

(defmethod update-base-size ((b checkbutton))
  (with-slots (font text padding) b
    (with-cairo (cr b)
      (select-font cr font)
      (let* ((fex (cairo:font-extents cr))
             (tex (cairo:text-extents cr text))
             (row-height (cairo:font-extents-height fex)))
        (cairo:with-text-extents ((xbr ybr width height) tex)
          (setf (base-width b) (truncate (+ row-height
                                            (max 1 (+ (* 6 padding) width))))
                (base-height b) (truncate (max 1 (+ (* 3 padding) row-height))))))))
  (redraw b))

(defmethod draw ((b checkbutton))
  (with-slots (font text padding style mark-color checked
               width height x-align y-align focus-mouse focus-key) b
    (let* ((area-color (if focus-mouse
                           (rgb-adjust-lumi (widget-background b) 1.1)
                           (widget-background b))))
      (with-cairo (cr b)
        ;; Clear background & draw border
        (set-source-rgb cr area-color)
        (cairo:paint cr)
        ;; Render text
        (select-font cr font)
        (let* ((fex (cairo:font-extents cr))
               (rh (cairo:font-extents-height fex))
               (tex (cairo:text-extents cr text))
               (p2 (* 2 padding))
               (text-x (+ (text-x (- width rh) tex x-align padding) rh p2))
               (text-y (text-y height fex tex y-align padding)))
          (cairo:move-to cr text-x text-y)
          (set-source-rgb cr (label-color b))
          (cairo:show-text cr text)
          ;; Render checkbox
          (let* ((x (1+ p2))
                 (w (- rh padding 2))
                 (y (+ text-y p2 2 (- rh)))
                 (relief (if checked :sunken :raised))
                 (color (if checked mark-color (widget-background b))))
            (set-source-rgb cr color)
            (cairo:rectangle cr x y w w)
            (cairo:fill-path cr)
            (draw-border cr x y w w color 1.5 relief)

            ;; Draw focus indicator
            (when focus-key
              (draw-focus-indicator cr padding padding
                                    (- width p2) (- height p2)))))))))

(defmethod get-checked ((b checkbutton))
  (with-slots (checked) b
    checked))

(defmethod (setf checkbutton-checked) (new-checked (b checkbutton))
  (setf (slot-value b 'checked) new-checked)
  (redraw b))

(defmethod set-checked ((b checkbutton) checked)
  (setf (checkbutton-checked b) checked))

(defmethod on-event :before ((b checkbutton) (e enter-notify-event))
  (setf (checkbutton-focus-mouse b) t)
  (redraw b))

(defmethod on-event :before ((b checkbutton) (e leave-notify-event))
  (setf (checkbutton-focus-mouse b) nil)
  (redraw b))

(defmethod on-event :before ((b checkbutton) (e focus-in-event))
  (setf (checkbutton-focus-key b) t)
  (redraw b))

(defmethod on-event :before ((b checkbutton) (e focus-out-event))
  (setf (checkbutton-focus-key b) nil)
  (redraw b))

(defmethod on-event :before ((b checkbutton) (e button-release-event))
  (with-slots (button) e
    (when (= 1 button)
      (with-slots (checked) b
        (setf checked (not checked))
        (redraw b)
        (when (checkbutton-focus-mouse b)
          (emit b :toggled))))))

(defmethod on-event :before ((b checkbutton) (e key-release-event))
  (with-slots (state keysym) e
    (when (and (null state) (eq :space keysym))
      (with-slots (checked) b
        (setf checked (not checked))
        (redraw b)
        (emit b :toggled)))))
