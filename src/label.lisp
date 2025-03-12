;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass label (canvas)
  ((font :initarg :font :reader get-font)
   (color :initarg :color :reader get-color)
   (text :initarg :text :reader get-text)
   (padding :initarg :padding :reader get-padding)
   (x-align :initarg :x-align :reader get-x-align)
   (y-align :initarg :y-align :reader get-y-align)))

(defmethod print-slots :after ((l label) stream)
  (with-slots (text) l
    (format stream " TEXT=~S" text)))

(defmethod initialize-instance :around
    ((l label)
     &rest args
     &key parent (background :inherit)
       (font (get-prop-value :ui.label.font))
       (color (get-prop-value :ui.label.text-color))
       (text "label") (padding 0)
       base-width base-height (x-align :left) (y-align :middle))

  (setf (getf args :base-width) base-width
        (getf args :base-height) base-height
        (getf args :font) font
        (getf args :color) color
        (getf args :text) text
        (getf args :padding) padding
        (getf args :x-align) x-align
        (getf args :y-align) y-align
        (getf args :background) (resolve-background background parent))
  (apply #'call-next-method l args))

(defmethod initialize-instance :after
    ((l label)
     &key)
  (update-base-size l))

(defmethod update-base-size ((l label))
  (with-slots (font text padding) l
    (with-cairo (cr l)
      (select-font cr font)
      (let* ((text-width (line-width cr text))
             (fex (cairo:font-extents cr))
             (row-height (cairo:font-extents-height fex)))
        (setf (base-width l) (+ (* 2 padding) text-width)
              (base-height l) (+ (* 2 padding) row-height)))))
  (redraw l))

(defmethod set-text ((l label) new-value)
  (setf (slot-value l 'text) new-value)
  (update-base-size l))

(defmethod set-font ((l label) new-value)
  (setf (slot-value l 'font) new-value)
  (update-base-size l))

(defmethod set-color ((l label) new-value)
  (setf (slot-value l 'color) new-value)
  (redraw l))

(defmethod set-padding ((l label) new-value)
  (setf (slot-value l 'padding) new-value)
  (update-base-size l))

(defmethod set-x-align ((l label) new-value)
  (setf (slot-value l 'x-align) new-value)
  (update-base-size l))

(defmethod set-y-align ((l label) new-value)
  (setf (slot-value l 'y-align) new-value)
  (update-base-size l))

(defmethod draw ((l label))
  (with-slots (font color text padding width height x-align y-align) l
    (with-cairo (cr l)
      ;; Clear background
      (set-source-rgb cr (widget-background l))
      (cairo:paint cr)
      ;; Render text
      (select-font cr font)
      (let* ((fex (cairo:font-extents cr))
             (tex (cairo:text-extents cr text))
             (text-x (text-x width tex x-align padding))
             (text-y (text-y height fex tex y-align padding)))
        (cairo:move-to cr text-x text-y)
        (set-source-rgb cr color)
        (cairo:show-text cr text)))))
