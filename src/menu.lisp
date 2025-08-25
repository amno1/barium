;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass menu (window)
  ((parent-item :initform nil :initarg :parent-item)
   (items :initarg :items)
   (opened :initform nil :accessor menu-opened)))

(defmethod print-slots ((m menu) stream)
  (with-slots (parent-item items) m
    (format stream " PARENT-ITEM=~A ITEMS=~A"
            parent-item items)))

(defmethod initialize-instance :around
    ((m menu)
     &rest args
     &key parent-item items popup-for
       (border-width 1) (border-color #x000000)
       (background (get-prop-value :ui.menu.background)))

  (setf (getf args :override-redirect) t
        (getf args :border-width) border-width
        (getf args :border-color) border-color
        (getf args :background) background)
  (apply #'call-next-method m args))

(defmethod initialize-instance :after
    ((m menu)
     &key)

  (with-slots (items parent-item) m
    (loop for i in items
          for n = 1 then (1+ n)
          do (let ((w (make-menu-item m i)))
               (grid-attach w n 1)))

    (when parent-item
      (grid-col-configure m 1 :min-size (widget-width parent-item)))

    (with-event (m button-press-event ())
      (collapse-up m))

    (with-event (m key-press-event ())
      (collapse-up m))))

(defun popup (w items attach)
  (with-slots (x y width height parent) w
    (let* ((px (ecase attach
                 (:bottom x)
                 (:right (+ x (1- width)))))
           (py (ecase attach
                 (:bottom (+ y (1- height)))
                 (:right (1- y)))))
      (popup-menu parent px py items w))))

(defmethod popup-menu ((w widget) px py items &optional parent-item)
  "Popup a menu of `items' over widget `w' at coordinates `px' and `py'.
`parent-item' is used internally in case of cascading menus; it should not
be specified by user code triggering a context popup."
  (with-objects ()
      ((m menu :items items :parent-item parent-item :popup-for w :x px :y py))
    (show m)
    m))

(defmethod collapse-up ((m menu))
  (with-slots (parent-item) m
    (close-window m)
    (when parent-item
      (collapse-up parent-item))))

(defmethod collapse-down ((m menu))
  (with-slots (opened) m
    (when opened
      (collapse-down opened)
      (setf opened nil))
    (close-window m)))
