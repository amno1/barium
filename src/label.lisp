;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass label (canvas)
  ((font :initarg :font :accessor label-font)
   (color :initarg :color :accessor label-color)
   (text :initarg :text :accessor label-text)
   (padding :initarg :padding :accessor label-padding)
   (x-align :initarg :x-align :accessor x-align)
   (y-align :initarg :y-align :accessor y-align)))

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
      (let* ((fex (cairo:font-extents cr))
             (tex (cairo:text-extents cr text))
             (row-height (cairo:font-extents-height fex)))
        (cairo:with-text-extents ((xbr ybr width height xadv) tex)
          (setf (base-width l) (truncate (max 1 (+ (* 2 padding) xadv)))
                (base-height l) (truncate (max 1 (+ (* 2 padding) row-height))))))))
  (redraw l))

(defmethod get-text ((l label))
  (slot-value l 'text))

(defmethod (setf label-text) (new-text (l label))
  (setf (slot-value l 'text) new-text)
  (update-base-size l))

(defmethod set-text ((l label) text)
  (setf (label-text l) text))

(defmethod (setf label-font) (new-font (l label))
  (setf (slot-value l 'font) new-font)
  (update-base-size l))

(defmethod set-font ((l label) font)
  (setf (label-font l) font))

(defmethod (setf label-color) (new-color (l label))
  (setf (slot-value l 'color) new-color)
  (redraw l))

(defmethod set-color ((l label) color)
  (setf (label-color l) color))

(defmethod (setf label-padding) (new-padding (l label))
  (setf (slot-value l 'padding) new-padding)
  (update-base-size l))

(defmethod set-padding ((l label) padding)
  (setf (label-padding l) padding))

(defmethod (setf label-x-align) (new-x-align (l label))
  (setf (slot-value l 'x-align) new-x-align)
  (update-base-size l))

(defmethod set-x-align ((l label) x-align)
  (setf (label-x-align l) x-align))

(defmethod (setf label-y-align) (new-y-align (l label))
  (setf (slot-value l 'y-align) new-y-align)
  (update-base-size l))

(defmethod set-y-align ((l label) y-align)
  (setf (label-y-align l) y-align))

(defmethod draw ((l label))
  (with-slots (font text padding width height x-align y-align) l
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
        (set-source-rgb cr (label-color l))
        (cairo:show-text cr text)))))
