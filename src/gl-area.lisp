;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass gl-area (widget)
  ((vi :initarg :vi :accessor gl-vi)
   (cmap :initarg :cmap :accessor gl-cmap)
   (ctx :initarg :ctx :accessor gl-ctx)
   (drawable :initarg :drawable :accessor gl-drawable)))

(defmethod initialize-instance :around
    ((gl gl-area)
     &rest args
     &key (x 0) (y 0) width height
       event-flags)

  (let* ((base-width (or width 16))
         (base-height (or height 16))
         (vi (glx:choose-visual
              *dpy* 0 (list :rgba t :depth-size 24 :double-buffer t))))
    (multiple-value-bind (visual depth) (xlib:visual-info-decompose vi)
      (let ((cmap (xlib:create-colormap *dpy* *root-window* visual :alloc-none)))
        (setf (getf args :x) (resolve-x x base-width)
              (getf args :y) (resolve-y y base-height)
              (getf args :base-width) base-width
              (getf args :base-height) base-height
              (getf args :req-width) width
              (getf args :req-height) height
              (getf args :event-flags) event-flags
              (getf args :vi) vi
              (getf args :cmap) cmap
              (getf args :depth) depth
              (getf args :visual) visual
              (getf args :colormap) cmap)
        (apply #'call-next-method gl args)))))

(defmethod initialize-instance :after
    ((gl gl-area)
     &key vi)

  (setf (gl-ctx gl) (glx:create-context *dpy* vi)))

(defmethod gl-make-current ((gl gl-area))
  (when (and (widget-xwin gl) (widget-mapped gl))
    (glx:make-current *dpy* (widget-xwin gl) (gl-ctx gl))))

(defmethod gl-swap-buffers ((gl gl-area))
  (when (and (widget-xwin gl) (widget-mapped gl))
    (glx:swap-buffers *dpy* (widget-xwin gl))))

(defmethod on-event ((gl gl-area) (e map-notify-event))
  (gl-make-current gl))

(defmethod on-event :before ((gl gl-area) (e resize-event))
  (gl-make-current gl))

(defmethod draw :before ((gl gl-area))
  (gl-make-current gl))

(defmethod draw :after ((gl gl-area))
  (gl-swap-buffers gl))

(defmethod on-event :before ((gl gl-area) (e destroy-notify-event))
  (with-slots (vi cmap ctx) gl
    (when ctx
      (glx:release-context *dpy*)
      (glx:destroy-context *dpy* ctx)
      (setf ctx nil))
    (when vi
      (xlib:free vi)
      (setf vi nil))
    (when cmap
      (xlib:free-colormap *dpy* cmap)
      (setf cmap nil))))
