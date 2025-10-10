;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass menubar (container)
  ((items :initarg :menu)
   (widgets :initform nil)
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
  (with-slots (items widgets parent) m
    (loop for i in items
          for row = 1 then (1+ row)
          for n = 0 then (if (eq i :separator) n (1+ n))
          do (case i
               (:separator
                (grid-col-configure m row :weight 1))
               (t
                (let ((w (make-menubar-item m (append i (list :idx n)))))
                  (push w widgets)
                  (with-slots (accel-key) w
                    (when accel-key
                      (let* ((keysym (xlib:charcode-keysym (char-code accel-key)))
                             (key-spec (if keysym (list :alt keysym))))
                        (when key-spec
                          (with-registered-key parent key-spec k
                            (activate w))))))
                  (grid-attach w 1 row)))))
    (setf widgets (nreverse widgets))))

(defmethod select-prev ((m menubar))
  (with-slots (opened widgets) m
    (when opened
      (with-slots (idx) opened
        (set-focus-inhibit m t)
        (collapse-down opened)
        (let ((w (if (> idx 0)
                     (nth (1- idx) widgets)
                     (nth (1- (length widgets)) widgets))))
          (activate w))))))

(defmethod select-next ((m menubar))
  (with-slots (opened widgets) m
    (when opened
      (with-slots (idx) opened
        (set-focus-inhibit m t)
        (collapse-down opened)
        (let ((w (if (< idx (1- (length widgets)))
                     (nth (1+ idx) widgets)
                     (nth 0 widgets))))
          (activate w))))))

;; This is a kludge to prevent auto-generated X focus events interfere
;; with our manual focus setting in case the pointer is over a menubar
;; item when the focus is programmatically moved to another item
;; (e.g., in response to an arrow key). In such case, in response to
;; collapsing the currently open menu, X generates focus-in on the
;; menubar item under the pointer. We set focus-inhibit prior to this
;; so it does not result in the old menu reopening as if the mouse
;; moved back there.
(defmethod set-focus-inhibit ((m menubar) value)
  (with-slots (widgets) m
    (dolist (w widgets)
      (setf (menubar-item-focus-inhibit w) value)))
  (when value
    ;; Schedule turning off this inhibit after a small interval. If we
    ;; left it on undefinitely, were the pointer *not* over a
    ;; menubar-item, then the next time it hovers over one the menu
    ;; won't be opened due to the focus-inhibit still being in place.
    (add-event-source
     (make-instance 'deferred-lambda
                    :interval 1/10
                    :lambda (lambda () (set-focus-inhibit m nil))))))
