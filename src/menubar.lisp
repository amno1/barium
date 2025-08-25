;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass menubar (container kbd-receiver pointer-focus-receiver)
  ((menu ::initarg :menu)
   (opened :initform nil :accessor menubar-opened)))

(defmethod initialize-instance :around
    ((m menubar)
     &rest args
     &key parent menu (background (get-prop-value :ui.menu.background)))

  (setf (getf args :background) (resolve-background background parent))
  (apply #'call-next-method m args))

(defmethod initialize-instance :after
    ((m menubar)
     &key)
  (with-slots (menu) m
    (loop for i in menu
          for n = 1 then (1+ n)
          do (let ((w (make-menubar-item m i)))
               (grid-attach w 1 n)))))
