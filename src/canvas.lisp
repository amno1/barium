;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Superclass for all Cairo-drawable widgets

;; N.B.: the constructor keyword argument :buffered t enables optional
;; (double) buffering. This might help hide visual artifacts (intermediate or
;; partial drawing results) by directing client drawing to a backing surface,
;; and painting that to the widget surface in a single final operation.
;; Otherwise, client drawing happens directly on the widget surface (and the
;; backing surface is not allocated).

(defclass canvas (widget hscrollable vscrollable)
  ((widget-surface)
   (backing-surface :initform nil)))

(defmethod initialize-instance :after
    ((c canvas)
     &key buffered width height base-width base-height visual)

  (let* ((dpy (context-dpy *context*))
         (vis (or visual (xlib:default-visual dpy 0)))
         (w (or base-width width))
         (h (or base-height height)))
    (setf (slot-value c 'widget-surface)
          (cairo:xlib-surface-create dpy (widget-xwin c) vis w h))
    (when buffered
      (setf (slot-value c 'backing-surface)
            (cairo:image-surface-create :argb32 w h)))))

(defmethod on-event :before ((c canvas) (e resize-event))
  (with-slots (widget-surface backing-surface) c
    (with-slots (width height) e
      (cairo:xlib-surface-set-size widget-surface width height)
      (when backing-surface
        (cairo:surface-destroy backing-surface)
        (setf backing-surface (cairo:image-surface-create
                               :argb32 width height))))))

(defmethod on-event :before ((c canvas) (e destroy-notify-event))
  (with-slots (widget-surface backing-surface) c
    (when widget-surface
      (cairo:surface-destroy widget-surface)
      (setf widget-surface nil))
    (when backing-surface
      (cairo:surface-destroy backing-surface)
      (setf backing-surface nil))))

(defmethod draw :after ((c canvas))
  (with-slots (widget-surface backing-surface) c
    (when backing-surface
      (cairo:with-context (cr widget-surface)
        (cairo:set-source-surface cr backing-surface 0 0)
        (cairo:paint cr)))))

(defmethod get-surface ((c canvas))
  (or (slot-value c 'backing-surface)
      (slot-value c 'widget-surface)))

(defmacro with-cairo ((cr canvas) &body body)
  `(cairo:with-context (,cr (get-surface ,canvas))
     ,@body))
