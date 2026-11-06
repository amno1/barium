;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; A checkbutton with one of three styles:
;;   :toggle  - small toggle button
;;   :check   - box with check mark (default; NYI)
;;   :tick    - box with tick mark  (NYI)
;; N.B.: As long as the other styles are not implemented, all styles are
;; drawn as the small toggle button.

(defclass checkbutton (label kbd-receiver pointer-focus-receiver active-settable)
  ((style :initform :check :initarg :style :accessor checkbutton-style)
   (mark-color :initform #x6b8e23 :initarg :mark-color :accessor checkbutton-mark-color)
   (checked :initform nil :initarg :checked :accessor checkbutton-checked
            :reader get-checked)
   (depressed :initform nil)
   (key-depressed :initform nil)))

(defmethod print-slots :after ((b checkbutton) stream)
  (with-slots (checked) b
    (format stream " CHECKED=~A" checked)))

(defmethod initialize-instance :around
    ((b checkbutton)
     &rest args
     &key parent (background (get-prop-value :ui.widget.background))
       (font (get-prop-value :ui.button.font))
       (color (get-prop-value :ui.button.text-color))
       (text "checkbutton") (padding 2) (x-align :left) (y-align :center))

  (setf (getf args :font) font
        (getf args :color) color
        (getf args :text) text
        (getf args :padding) padding
        (getf args :x-align) x-align
        (getf args :y-align) y-align
        (getf args :background) (resolve-background background parent))
  (apply #'call-next-method b args))

(defmethod update-base-size ((b checkbutton))
  (with-slots (font text padding) b
    (with-cairo (cr b)
      (select-font cr font)
      (let* ((fex (cairo:font-extents cr))
             (tex (cached-text-extents cr text))
             (row-height (cairo:font-extents-height fex)))
        (cairo:with-text-extents ((xbr ybr width height) tex)
          (set-base-size b (+ row-height (* 6 padding) width)
                         (+ (* 3 padding) row-height))))))
  (redraw b))

(defmethod draw ((b checkbutton))
  (with-slots (font text padding style mark-color checked width height
               x-align y-align has-pointer-focus depressed key-depressed) b
    (let* ((highlight (and (get-active b) (or has-pointer-focus depressed)))
           (area-color (if highlight
                           (rgb-adjust-lumi (widget-background b) 1.1)
                           (widget-background b))))
      (with-cairo (cr b)
        ;; Clear background
        (set-source-rgb cr area-color)
        (cairo:paint cr)
        ;; Render text
        (select-font cr font)
        (let* ((fex (cairo:font-extents cr))
               (rh (cairo:font-extents-height fex))
               (tex (cached-text-extents cr text))
               (p2 (* 2 padding))
               (text-x (+ (text-x (- width rh) tex x-align padding) rh p2))
               (text-y (text-y height fex tex y-align padding)))
          (cairo:move-to cr text-x text-y)
          (set-source-rgb cr (get-color b))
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
            (when (has-kbd-focus b)
              (draw-focus-indicator cr 0 0 width height))))))))

(defmethod (setf checkbutton-checked) (new-value (b checkbutton))
  (with-signal-on-value-change (b checked :toggled)
    (setf (slot-value b 'checked) new-value)
    (redraw b)))

(defmethod set-checked ((b checkbutton) new-value)
  (setf (checkbutton-checked b) new-value))

(defmethod focus-changed-hook ((b checkbutton))
  (redraw b))

(defmethod on-event ((b checkbutton) (e button-press-event))
  (with-slots (depressed) b
    (with-slots (button) e
      (when (= 1 button)
        (setf depressed t)
        (redraw b)))))

(defmethod on-event ((b checkbutton) (e button-release-event))
  (with-slots (checked depressed) b
    (with-slots (button) e
      (when (and depressed (= 1 button))
        (setf depressed nil)
        (when (has-pointer-focus b)
          (setf checked (not checked))
          (emit b :toggled))
        (redraw b)))))

(defmethod on-event ((b checkbutton) (e key-press-event))
  (with-slots (key-depressed) b
    (with-slots (state keysym) e
      (when (and (null state) (or (eq :space keysym) (eq :return keysym)))
        (setf key-depressed t)
        (redraw b)
        t))))

(defmethod on-event ((b checkbutton) (e key-release-event))
  (with-slots (checked key-depressed) b
    (with-slots (state keysym) e
      (when (and key-depressed
                 (null state) (or (eq :space keysym) (eq :return keysym)))
        (setf checked (not checked)
              key-depressed nil)
        (redraw b)
        (emit b :toggled)
        t))))
