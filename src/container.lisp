;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Base class for widgets that act as containers, i.e., have
;; children and their own grid layout manager to arrange them.

(defclass container (widget hscrollable vscrollable)
  ((grid :initform nil :accessor grid)))

(defmethod initialize-instance :around
    ((c container)
     &rest args
     &key parent (background :inherit))

  (let ((bg (resolve-background background parent)))

    (setf (getf args :background) bg
          (getf args :backing-pixel) bg)
    (apply #'call-next-method c args)))

(defmethod initialize-instance :after
    ((c container)
     &key)

  (setf (grid c) (make-instance 'grid :owner c)))

(defmethod on-event :before ((c container) (e map-notify-event))
  (when (grid-widgets (grid c))
    (set-base-size c (base-width (grid c))
                   (base-height (grid c))))
  (show c))

(defmethod on-event :before ((c container) (e unmap-notify-event))
  (hide c))

(defmethod on-event :before ((c container) (e resize-event))
  (on-event (grid c) e))

(defmethod set-x-scroll :after ((c container) x-scroll)
  (set-x-scroll (grid c) x-scroll))

(defmethod set-y-scroll :after ((c container) y-scroll)
  (set-y-scroll (grid c) y-scroll))

(defmethod remove-child-hook ((c container) child)
  (grid-detach child))
