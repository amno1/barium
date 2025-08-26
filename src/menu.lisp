;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass menu (window)
  ;; The widget (menubar-item or menu-item) that opened us;
  ;; nil in case of a context popup
  ((parent-item :initform nil :initarg :parent-item)
   ;; List of menu-item descriptors
   (items :initarg :items)
   ;; List of menu-item widgets
   (widgets :initform nil)
   ;; Hash table of accelerator key bindings: keysym -> widget
   (accels :initform (make-hash-table :test 'eq))
   ;; Index of currently selected item, or nil
   (sel-idx :initform nil :accessor menu-sel-idx)
   ;; Currently open cascading sub-menu, if any, or nil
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

  (with-slots (items widgets accels parent-item) m
    (loop for i in items
          for n = 0 then (1+ n)
          do (let ((w (make-menu-item m (append i (list :idx n)))))
               (push w widgets)
               (with-slots (accel-key) w
                 (when accel-key
                   (let* ((keysym (xlib:charcode-keysym (char-code accel-key))))
                     (when keysym
                       (when (gethash keysym accels)
                         (format *error-output*
                                 "Warning: duplicate menu accelerator ~S~%"
                                 keysym))
                       (setf (gethash keysym accels) w)))))
               (grid-attach w (1+ n) 1)))
    (setf widgets (nreverse widgets))

    (when parent-item
      (grid-col-configure m 1 :min-size (widget-width parent-item)))))

(defmethod (setf menu-sel-idx) (new-sel-idx (m menu))
  (with-slots (sel-idx widgets) m
    (when (not (equal new-sel-idx sel-idx))
      (when sel-idx
        (set-selected (nth sel-idx widgets) nil))
      (setf sel-idx new-sel-idx)
      (set-selected (nth sel-idx widgets) t))))

(defmethod get-menubar ((m menu))
  (with-slots (parent-item) m
    (when parent-item
      (if (subtypep (type-of parent-item) 'menubar-item)
          (widget-parent parent-item)
          (get-menubar (widget-parent parent-item))))))

(defmethod on-event :before ((m menu) (e button-press-event))
  (collapse-up m))

(defmethod on-event :before ((m menu) (e key-press-event))
  (with-slots (sel-idx items widgets accels parent-item) m
    (with-slots (state keycode keysym text) e
      (cond
        ((eq keysym :escape)
         (collapse-up m))
        ((or (eq keysym :space) (eq keysym :return))
         (when sel-idx
           (activate (nth sel-idx widgets))))
        ((eq keysym :up)
         (let ((new-idx (if (and sel-idx (> sel-idx 0))
                            (1- sel-idx)
                            (1- (length widgets)))))
           (setf (menu-sel-idx m) new-idx)))
        ((eq keysym :down)
         (let ((new-idx (if (and sel-idx (< sel-idx (1- (length widgets))))
                            (1+ sel-idx)
                            0)))
           (setf (menu-sel-idx m) new-idx)))
        ((eq keysym :left)
         (when parent-item
           (if (subtypep (type-of parent-item) 'menu-item)
               (collapse-down parent-item)
               (select-prev (widget-parent parent-item)))))
        ((eq keysym :right)
         (if (and sel-idx (getf (nth sel-idx items) :menu))
             (activate (nth sel-idx widgets))
             (let ((menubar (get-menubar m)))
               (when menubar
                 (select-next menubar)))))
        (t (let ((aw (gethash keysym accels)))
             (when aw
               (with-slots (idx) aw
                 (setf (menu-sel-idx m) idx))
               (activate aw))))))))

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
