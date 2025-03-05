;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass range (event-source)
  ((min :initform 0 :initarg :min :reader range-min)
   (max :initform 100 :initarg :max :reader range-max)
   (page :initform 10 :initarg :page :reader range-page)
   (step :initform 1 :initarg :step :reader range-step)
   (current :initform 0 :initarg :current :reader range-current)))

(defmethod print-slots ((r range) stream)
  (with-slots (min max page step current) r
    (format stream "MIN=~A MAX=~A PAGE=~A STEP=~A CURRENT=~A"
            min max page step current)))

(defmethod print-object ((r range) stream)
  (print-unreadable-object (r stream :type t :identity t)
    (print-slots r stream)))

(defmethod initialize-instance :after
    ((r range) &key)
  (sanitize-values r))

(defmethod sanitize-values ((r range))
  (with-slots (min max current page step) r
    (setf max (max min max)
          page (clamp 0 page (- max min))
          step (clamp 0 step (- max min))
          current (clamp min current (- max page)))))

(defmacro signal-current-change ((range) &body body)
  (let ((old-current (gensym)))
    `(let ((,old-current (slot-value ,range 'current)))
       ,@body
       (unless (= ,old-current (slot-value ,range 'current))
         (emit ,range :value-changed)))))

(defmethod (setf range-min) (new-min (r range))
  (signal-current-change (r)
    (setf (slot-value r 'min) new-min)
    (sanitize-values r)))

(defmethod set-range-min ((r range) min)
  (setf (range-min r) min))


(defmethod (setf range-max) (new-max (r range))
  (signal-current-change (r)
    (setf (slot-value r 'max) new-max)
    (sanitize-values r)))

(defmethod set-range-max ((r range) max)
  (setf (range-max r) max))


(defmethod (setf range-page) (new-page (r range))
  (signal-current-change (r)
    (setf (slot-value r 'page) new-page)
    (sanitize-values r)))

(defmethod set-range-page ((r range) page)
  (setf (range-page r) page))


(defmethod (setf range-step) (new-step (r range))
  (signal-current-change (r)
    (setf (slot-value r 'step) new-step)
    (sanitize-values r)))

(defmethod set-range-step ((r range) step)
  (setf (range-step r) step))


(defmethod (setf range-current) (new-current (r range))
  (signal-current-change (r)
    (setf (slot-value r 'current) new-current)
    (sanitize-values r)))

(defmethod set-range-current ((r range) current)
  (setf (range-current r) current))
