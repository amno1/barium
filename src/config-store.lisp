;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

;; A config store is a set of hierarchically embedded hash tables
;; useful for storing application configuration & other state.
;; Its contents (either the complete tree or the subtree under a key)
;; can be obtained in proplist form. Updating happens by merging a
;; similarly structured (recursive) proplist into the existing store.

(in-package #:barium)

(defstruct config-merged-event props)

(defclass config-store (event-source)
  ((config :initform (make-hash-table))))

(defmethod initialize-instance :after
    ((cs config-store) &key default-props)

  (merge-props cs default-props))

(defmethod print-object ((cs config-store) stream)
    (print-unreadable-object (cs stream :type t)
      (with-slots (config) cs
        (format stream "~s" (get-props cs)))))

(defmethod merge-props ((cs config-store) props)
  (labels
      ((set-props (table props)
         (loop for key in props by #'cddr
               for value in (cdr props) by #'cddr do
                 (if (atom value)
                     (setf (gethash key table) value)
                     (let ((vt (or (gethash key table) (make-hash-table))))
                       (set-props vt value)
                       (setf (gethash key table) vt))))))
    (with-slots (config) cs
      (set-props config props)))
  (emit cs (make-config-merged-event :props props)))

(defmethod to-proplist ((ht hash-table))
  (let (result)
    (loop for k being the hash-keys in ht using (hash-value v) do
      (progn
        (push k result)
        (push (to-proplist v) result)))
    (nreverse result)))

(defmethod to-proplist (value)
  value)

(defmethod get-props ((cs config-store) &optional key-path)
  (labels
      ((getc (config key)
         (if (null key)
             (to-proplist config)
             (getc (gethash (car key) config) (cdr key)))))
    (with-slots (config) cs
      (getc config key-path))))
