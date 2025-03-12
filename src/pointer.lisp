;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Supplemental base class for widgets wishing to keep tabs on whether they
;; have pointer focus (e.g., because they want to draw themselves as highlighted
;; on mouseover).
(defclass pointer-focus-receiver ()
  ((has-pointer-focus :initform nil :reader has-pointer-focus)))

(defmethod initialize-instance :around
    ((w pointer-focus-receiver)
     &rest args
     &key event-flags)

  (let ((evf (union event-flags '(:enter-window-mask
                                  :leave-window-mask))))

    (setf (getf args :event-flags) evf)
    (apply #'call-next-method w args)))

(defmethod on-event :before ((w pointer-focus-receiver) (e enter-notify-event))
  (with-slots (has-pointer-focus) w
      (setf has-pointer-focus t))
  (focus-changed-hook w))

(defmethod on-event :before ((w pointer-focus-receiver) (e leave-notify-event))
  (with-slots (has-pointer-focus) w
      (setf has-pointer-focus nil))
  (focus-changed-hook w))

(defmethod focus-changed-hook ((w pointer-focus-receiver))
  "Called both on acquiring and losing focus. Widgets will normally
want to redraw themselves on such occasions."
  )
