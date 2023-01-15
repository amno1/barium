(in-package #:barium)

(defun print-hash-table (tab)
  (loop
    for k being the hash-keys in tab using (hash-value v)
    do (format t "~&~A -> ~A~%" k v)))

(defun text-width (string)
  (* 9 (length string)))

(defun text-height (string)
  18)

(defvar +text-baseline+ 15)
