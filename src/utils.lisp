(in-package #:barium)

(defun count-evt (tab evt)
  (let ((cnt (or (gethash evt tab) 0)))
    (setf (gethash evt tab) (1+ cnt))))

(defun print-hash-table (tab)
  (loop
    for k being the hash-keys in tab using (hash-value v)
    do (format t "~&~A -> ~A~%" k v)))

;;(defvar *font* "-*-lucida-medium-r-*-*-12-*-*-*-*-*-*")
;;(defvar *font* "-adobe-helvetica-medium-r-normal--0-0-75-75-p-0-iso10646-1")
;;(defvar *font* "-misc-fixed-medium-r-normal--18-120-100-100-c-90-iso10646-1")
(defvar *font* "-misc-fixed-medium-r-normal--20-200-75-75-c-100-iso10646-1")

(defun text-width (string)
  (* 10 (length string)))

(defun text-height (string)
  22)

(defvar +text-baseline+ 17)
