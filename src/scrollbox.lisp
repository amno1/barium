;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Container for a single child widget, wrapping it with a
;; horizontal or vertical scrollbar, or both. When creating
;; the child, its :parent must be set to the scrollbox. Then,
;; once both widgets exist, the scrollbox method set-client
;; must be called.

(defclass scrollbox (widget)
  (; config
   (hscroll :initform nil :initarg :hscroll :accessor scrollbox-hscroll)
   (vscroll :initform nil :initarg :vscroll :accessor scrollbox-vscroll)
   (sb-size :initform 16 :initarg :sb-size :accessor scrollbox-sb-size)
   ; widget refs
   (hscrollbar :initform nil :reader get-hscrollbar)
   (vscrollbar :initform nil :reader get-vscrollbar)
   (client :initform nil :reader get-client)))

(defmethod initialize-instance :around
    ((sb scrollbox)
     &rest args
     &key parent (background (get-prop-value :ui.widget.background)))

  (let ((bg (resolve-background background parent)))

    (setf (getf args :background) bg
          (getf args :backing-pixel) bg)
    (apply #'call-next-method sb args)))

(defmethod initialize-instance :after
    ((sb scrollbox)
     &key hscroll vscroll sb-size)

  (with-slots (width height hscrollbar vscrollbar) sb
    (when hscroll
      (setf hscrollbar (make-instance
                        'hscrollbar
                        :parent sb
                        :x 0 :y (- height sb-size)
                        :width (if vscroll (- width sb-size) width)
                        :height sb-size))
      (show hscrollbar))
    (when vscroll
      (setf vscrollbar (make-instance
                        'vscrollbar
                        :parent sb
                        :x (- width sb-size) :y 0
                        :width sb-size
                        :height (if hscroll (- height sb-size) height)))
      (show vscrollbar))))

(defmethod update-size ((sb scrollbox))
  (with-slots (width height hscroll vscroll sb-size hscrollbar vscrollbar client) sb
    (resize client
            (if vscroll (- width sb-size) width)
            (if hscroll (- height sb-size) height))

    (when hscroll
      (move hscrollbar 0 (- height sb-size))
      (resize hscrollbar (if vscroll (- width sb-size) width) sb-size))

    (when vscroll
      (move vscrollbar (- width sb-size) 0)
      (resize vscrollbar sb-size (if hscroll (- height sb-size) height)))))

(defmethod set-client ((sb scrollbox) cli)
  (with-slots (width height hscroll vscroll sb-size hscrollbar vscrollbar client) sb
    (setf client cli)
    (move client 0 0)
    (update-size sb)
    (show client)
    (when hscroll
      (hscrollbar-bind hscrollbar client))
    (when vscroll
      (vscrollbar-bind vscrollbar client))))

(defmethod on-event ((sb scrollbox) (e resize-event))
  (update-size sb))
