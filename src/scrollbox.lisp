;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Container for a single child widget, wrapping it with a
;; horizontal or vertical scrollbar, or both. When creating
;; the child, its :parent must be set to the scrollbox.

(defclass scrollbox (widget)
  (; config
   (hscroll :initarg :hscroll :accessor scrollbox-hscroll)
   (vscroll :initarg :vscroll :accessor scrollbox-vscroll)
   (sb-size :initarg :sb-size :accessor scrollbox-sb-size)
   ; widget refs
   (hscrollbar :initform nil :reader get-hscrollbar)
   (vscrollbar :initform nil :reader get-vscrollbar)
   (client :initform nil :reader get-client)))

(defmethod initialize-instance :around
    ((sb scrollbox)
     &rest args
     &key parent (hscroll :auto) (vscroll :auto) (sb-size 18)
       (background (get-prop-value :ui.widget.background)))

  (let ((bg (resolve-background background parent)))

    (setf (getf args :hscroll) hscroll
          (getf args :vscroll) vscroll
          (getf args :sb-size) sb-size
          (getf args :background) bg
          (getf args :backing-pixel) bg)
    (apply #'call-next-method sb args)))

(defmethod initialize-instance :after
    ((sb scrollbox)
     &key hscroll vscroll sb-size)

  (let ((*add-child-hook* nil))
    (with-slots (width height hscrollbar vscrollbar) sb
      (when hscroll
        (setf hscrollbar (make-instance
                          'hscrollbar
                          :parent sb :x 0 :y (- height sb-size)
                          :width (if vscroll (- width sb-size) width) :height sb-size))
        (show hscrollbar))
      (when vscroll
        (setf vscrollbar (make-instance
                          'vscrollbar
                          :parent sb :x (- width sb-size) :y 0 :width sb-size
                          :height (if hscroll (- height sb-size) height)))
        (show vscrollbar)))))

(defmethod show-hscroll ((sb scrollbox))
  (with-slots (width height hscroll vscroll sb-size client) sb
    (ecase hscroll
      ((nil) nil)
      ((t) t)
      (:auto
       (cond ((<= (base-width client) (- width sb-size)) nil)
             ((<= (base-width client) width)
              (ecase vscroll
                ((nil) nil)
                ((t) t)
                (:auto (> (base-height client) height))))
             (t t))))))

(defmethod show-vscroll ((sb scrollbox))
  (with-slots (width height hscroll vscroll sb-size client) sb
    (ecase vscroll
      ((nil) nil)
      ((t) t)
      (:auto
       (cond ((<= (base-height client) (- height sb-size)) nil)
             ((<= (base-height client) height)
              (ecase hscroll
                ((nil) nil)
                ((t) t)
                (:auto (> (base-width client) width))))
             (t t))))))

(defmethod update-size ((sb scrollbox))
  (with-slots (width height hscroll vscroll sb-size hscrollbar vscrollbar client) sb
    (let ((show-h (show-hscroll sb))
          (show-v (show-vscroll sb)))

      (resize client
              (if show-v (- width sb-size) width)
              (if show-h (- height sb-size) height))

      (when hscroll
        (if show-h
            (progn
              (show hscrollbar)
              (move hscrollbar 0 (- height sb-size))
              (resize hscrollbar (if show-v (- width sb-size) width) sb-size))
            (hide hscrollbar)))

      (when vscroll
        (if show-v
            (progn
              (show vscrollbar)
              (move vscrollbar (- width sb-size) 0)
              (resize vscrollbar sb-size (if show-h (- height sb-size) height)))
            (hide vscrollbar))))))

(defmethod add-child-hook ((sb scrollbox) (child widget))
  (with-slots (width height hscroll vscroll sb-size hscrollbar vscrollbar client) sb
    (when client
      (error "Scrollbox already has a client"))
    (setf client child)
    (move client 0 0)
    (update-size sb)
    (show client)
    (when hscroll
      (hscrollbar-bind hscrollbar client)
      (with-signal client :base-width-changed
        (update-size sb)))
    (when vscroll
      (vscrollbar-bind vscrollbar client)
      (with-signal client :base-height-changed
        (update-size sb)))))

(defmethod on-event ((sb scrollbox) (e resize-event))
  (update-size sb))
