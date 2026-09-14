;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass event-source ()
  ((listeners :initform (make-hash-table :test 'eq))))

;; Binding listeners and emitting signals
(defmethod bind ((es event-source) evt fun)
  (with-slots (listeners) es
    (let ((ref (gensym "BIND")))
      (push (list ref fun) (gethash evt listeners))
      ref)))

(defmacro with-event ((evsrc event slots) &body body)
  ;; Transform slots' elements into the symbol-package of event
  ;; to make with-event usable both within and outside of barium.
  (let* ((evpak (symbol-package event))
         (pak-slots (mapcar #'(lambda (s)
                                (find-symbol (format nil "~s" s) evpak))
                            slots))
         (pairs (mapcar #'list slots pak-slots)))
    `(bind ,evsrc ',event
           #'(lambda (,evsrc ,event)
               (declare (ignorable ,evsrc))
               (with-slots ,pairs ,event
                 ,@body)))))

(defmacro with-signal (evsrc signal &body body)
  (let ((es (if (consp evsrc) evsrc (list evsrc))))
    `(let ((fn #'(lambda (,(car es))
                   (declare (ignorable ,(car es)))
                   ,@body)))
       ,@(loop for e in es collect `(bind ,e ,signal fn)))))

(defmethod unbind ((es event-source) ref)
  (with-slots (listeners) es
    (maphash #'(lambda (ev-type ev-listeners)
                 (setf (gethash ev-type listeners)
                       (remove-if #'(lambda (li) (eq (car li) ref)) ev-listeners)))
             listeners)))

(defmethod emit ((es event-source) event)
  (with-slots (listeners) es
    (let ((event-name (class-name (class-of event))))
      (loop for (ref fun) in (gethash event-name listeners) do
        (funcall fun es event)))))

(defmethod emit ((es event-source) (sig symbol))
  (with-slots (listeners) es
    (loop for (ref fun) in (gethash sig listeners) do
      (funcall fun es))))

(defmacro with-signal-on-value-change ((evsrc slot signal) &body body)
  (let ((old-value (gensym))
        (return-value (gensym)))
    `(let ((,old-value (slot-value ,evsrc ',slot))
           (,return-value (progn ,@body)))
       (unless (equal ,old-value (slot-value ,evsrc ',slot))
         (emit ,evsrc ,signal))
       ,return-value)))
