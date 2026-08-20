;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Active-settable widgets are such that have a toggle for being
;; active or inactive.  Setting their state can be performed either
;; passing `:active nil' in the initializer list, or at runtime via
;; calling `set-active'.
;;
;; In the inactive state, widgets are drawn greyed out and user
;; interaction with them is disabled.
;;
;; To make a widget active-settable, include `active-settable' as a
;; superclass. Further widget-specific adjustments might be necessary
;; for a consistent user experience, such as setting the widget's
;; cursor or other properties in response to activeness. These can be
;; taken care of in a widget-specific :after method on `set-active'.

(defclass active-settable ()
  ((active :initform t :initarg :active :accessor active)))

(defmethod get-active ((obj t))
  t)
(defmethod get-active ((as active-settable))
  (active as))

(defmethod set-active ((as active-settable) value)
  (setf (active as) value))

(defmethod (setf active) (new-value (as active-settable))
  (with-slots (active) as
    (setf active new-value)
    (when (and (base:instance-of kbd-receiver as) (not new-value))
      (kbd-arbiter-focus-next (slot-value as 'kbd-arbiter))))
  (redraw as))

(defmethod draw :after ((as active-settable))
  (with-slots (active background) as
    (unless active
      (with-cairo (cr as)
        (set-source-rgba cr (+ (* background 256) 96))
        (cairo:paint cr)))))

(defmacro active-settable.gate-event (evt)
  `(defmethod on-event :around ((as active-settable) (e ,evt))
     (with-slots (active) as
       (when active
         (call-next-method)))))

(active-settable.gate-event enter-notify-event)
(active-settable.gate-event leave-notify-event)
(active-settable.gate-event button-press-event)
(active-settable.gate-event button-release-event)
(active-settable.gate-event motion-notify-event)
(active-settable.gate-event key-press-event)
(active-settable.gate-event key-release-event)
