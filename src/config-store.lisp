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
    ((cs config-store) &key default-props pathname)

  (merge-props cs default-props)
  (when pathname
    (load-props cs pathname)))

(defmethod print-object ((cs config-store) stream)
    (print-unreadable-object (cs stream :type t)
      (with-slots (config) cs
        (format stream "~s" (get-props cs)))))

(defun proplist-p (v)
  (and (listp v)
       (> (length v) 0)
       (= (mod (length v) 2) 0)
       (loop for k in v by #'cddr always (symbolp k))))

(defmethod merge-props ((cs config-store) props)
  (labels
      ((set-props (table props)
         (loop for key in props by #'cddr
               for value in (cdr props) by #'cddr do
                 (if (proplist-p value)
                     (let ((vt (or (gethash key table) (make-hash-table))))
                       (set-props vt value)
                       (setf (gethash key table) vt))
                     (setf (gethash key table) value)))))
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

(defmethod load-props ((cs config-store) pathname)
  "Read and merge props from the file specified by `pathname'. If the file does
not exist, this is a silent no-op."
  (with-open-file (in pathname :if-does-not-exist nil)
    (when in
      (merge-props cs (with-standard-io-syntax
                        (let ((*read-eval* nil))
                          (read in)))))))

(defmethod save-props ((cs config-store) pathname &optional comment)
  "Write props to the file specified by `pathname', creating it if necessary.
Any existing contents are overwritten."
  (let ((props (get-props cs)))
    (ensure-directories-exist pathname)
    (with-open-file (out pathname :direction :output
                                  :if-exists :supersede)
      (format out ";;;; -*- Lisp -*-~%")
      (when comment
        (format out ";;;; ~A~%" comment))
      (format out ";;;; Written by Barium config-store.~%")
      (with-standard-io-syntax
        (let ((*print-readably* nil))
          (write-proplist out props 0))))))

(defun write-proplist (out props ident)
  (let ((istr (make-string ident :initial-element #\Space)))
    (format out "~%~A(" istr)
    (loop for key in props by #'cddr
          for value in (cdr props) by #'cddr
          for n = 0 then (1+ n) do
            (when (> n 0)
              (format out "~%~A " istr))
            (format out "~S" key)
            (if (proplist-p value)
                (write-proplist out value (1+ ident))
                (format out " ~S" value)))
    (format out ")")))
