;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Holds image data read from a PNG image file on a Cairo surface.
;; Manages lifetime of Cairo surface.

(defclass image ()
  ((source :initarg :source :accessor image-source)
   (cairo-surface :initarg :cairo-surface :accessor cairo-surface)))

(defmethod initialize-instance :around
    ((i image)
     &rest args
     &key source)

  (setf (getf args :source) source)
  (apply #'call-next-method i args))

(defmethod initialize-instance :after
    ((i image)
     &key)
  (update-surface i))

(defmethod update-surface ((i image))
  (with-slots (source) i
    (let ((surface (cairo:image-surface-create-from-png (namestring source))))
      (setf (cairo-surface i) surface)
      (trivial-garbage:finalize i (lambda ()
                                    (cairo:surface-destroy surface))))))

(defmethod get-width ((i image))
  (cairo:image-surface-get-width (cairo-surface i)))

(defmethod get-height ((i image))
  (cairo:image-surface-get-height (cairo-surface i)))

(defmethod get-source ((i image))
  (image-source i))

(defmethod set-source ((i image) source)
  (setf (image-source i) source))

(defmethod (setf image-source) (source (i image))
  (setf (slot-value i 'source) source)
  (update-surface i))

(defmethod get-surface ((i image))
  (cairo-surface i))
