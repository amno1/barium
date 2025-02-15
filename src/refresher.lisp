;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Base class for objects with a need for per-frame refresh (animations, etc.)
(defclass refresher ()
  ((refresh-enabled :initform nil
                    :initarg :refresh-enabled
                    :accessor refresh-enabled)
   (refresh-fun :initform nil
                :initarg :refresh-fun
                :accessor refresh-fun)))

(defmethod (setf refresh-enabled) (new-value (obj refresher))
  (if new-value
      (enable-refresh obj)
      (disable-refresh obj))
  (setf (slot-value obj 'refresh-enabled) new-value))

(defmethod on-event :before ((obj refresher) (e destroy-notify-event))
  (setf (refresh-enabled obj) nil))

(defmethod refresh ((obj refresher))
  (with-slots (refresh-enabled refresh-fun) obj
    (when (and refresh-enabled refresh-fun)
      (funcall refresh-fun))))

;; API functions
(defmethod refresh-enable ((obj refresher))
  (setf (refresh-enabled obj) t))
(defmethod refresh-disable ((obj refresher))
  (setf (refresh-enabled obj) nil))

(defmacro with-refresh (obj &body body)
  `(setf (refresh-fun ,obj) #'(lambda () ,@body)))
