;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass button (label kbd-receiver pointer-focus-receiver active-settable)
  ((figure :initform nil :initarg :figure :accessor button-figure)
   (image :initform nil :initarg :image :accessor button-image)
   (image-scale :initform 1.0 :initarg :image-scale :accessor button-image-scale)
   (depressed :initform nil)
   (key-depressed :initform nil)))

(defmethod print-slots :after ((b button) stream)
  (with-slots (depressed key-depressed) b
    (format stream " DEPRESSED=~A KEY-DEPRESSED=~A"
            depressed key-depressed)))

(defmethod initialize-instance :around
    ((b button)
     &rest args
     &key parent (background (get-prop-value :ui.widget.background))
       (font (get-prop-value :ui.button.font))
       (color (get-prop-value :ui.button.text-color))
       (text "button") (padding 5) (x-align :center) (y-align :center))

  (setf (getf args :font) font
        (getf args :color) color
        (getf args :text) text
        (getf args :padding) padding
        (getf args :x-align) x-align
        (getf args :y-align) y-align
        (getf args :background) (resolve-background background parent))
  (apply #'call-next-method b args))

(defmethod update-base-size ((b button))
  (with-slots (figure image image-scale padding) b
    (cond
      (image
       (let ((width (* (get-width image) image-scale))
             (height (* (get-height image) image-scale)))
         (set-base-size b (+ (* 2 padding) width)
                        (+ (* 2 padding) height))))
      ((not figure)
       (call-next-method)))))

(defmethod draw ((b button))
  (with-slots (font text figure image image-scale padding
               width height x-align y-align
               has-pointer-focus depressed key-depressed) b
    (let* ((highlight (and (get-active b) (or has-pointer-focus depressed)))
           (impressed (or (and has-pointer-focus depressed) key-depressed))
           (area-color (if highlight
                           (rgb-adjust-lumi (widget-background b) 1.1)
                           (widget-background b)))
           (relief (if impressed :sunken :raised)))
      (with-cairo (cr b)
        ;; Clear background
        (set-source-rgb cr area-color)
        (cairo:paint cr)
        (cond
          (image      ;; Paint image
           (let ((ofs (if impressed (+ padding 1) padding)))
             (cairo:scale cr image-scale image-scale)
             (cairo:set-source-surface cr (get-surface image)
                                       (/ ofs image-scale)
                                       (/ ofs image-scale))
             (cairo:paint cr)))
          (figure    ;; Draw figure
           (let ((ofs (if impressed 1 0)))
             (draw-figure cr ofs ofs width height (get-color b) figure)))
          (t         ;; Else render text
           (select-font cr font)
           (let* ((fex (cairo:font-extents cr))
                  (tex (cached-text-extents cr text))
                  (ofs (if impressed 1 0))
                  (text-x (+ (text-x width tex x-align padding) ofs))
                  (text-y (+ (text-y height fex tex y-align padding) ofs)))
             (cairo:move-to cr text-x text-y)
             (set-source-rgb cr (get-color b))
             (cairo:show-text cr text)))))

      (with-cairo (cr b)
        ;; Draw border
        (draw-border cr 0 0 width height (widget-background b) 1.5 relief)
        ;; Draw focus indicator
        (when (has-kbd-focus b)
          (let ((ofs (if impressed 0 1)))
            (draw-focus-indicator cr 0 0 (- width ofs) (- height ofs))))))))

(defmethod focus-changed-hook ((b button))
  (redraw b))

(defmethod on-event ((b button) (e button-press-event))
  (with-slots (depressed) b
    (with-slots (button) e
      (when (= 1 button)
        (setf depressed t)
        (redraw b)))))

(defmethod on-event ((b button) (e button-release-event))
  (with-slots (depressed) b
    (with-slots (button) e
      (when (and depressed (= 1 button))
        (setf depressed nil)
        (redraw b)
        (when (has-pointer-focus b)
          (emit b :clicked))))))

(defmethod on-event ((b button) (e key-press-event))
  (with-slots (key-depressed) b
    (with-slots (state keysym) e
      (when (and (null state) (or (eq :space keysym) (eq :return keysym)))
        (setf key-depressed t)
        (redraw b)
        t))))

(defmethod on-event ((b button) (e key-release-event))
  (with-slots (key-depressed) b
    (with-slots (state keysym) e
      (when (and key-depressed
                 (null state) (or (eq :space keysym) (eq :return keysym)))
        (setf key-depressed nil)
        (redraw b)
        (emit b :clicked)
        t))))
