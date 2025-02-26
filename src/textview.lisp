;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass textview (label)
  ((wrap :initarg :wrap :accessor textview-wrap)))

(defmethod initialize-instance :around
    ((tv textview)
     &rest args
     &key (text "textview") (wrap :word)
       event-flags)

  (let ((evf (union event-flags '(:enter-window-mask
                                  :leave-window-mask
                                  :focus-change-mask))))
    (setf (getf args :text) text
          (getf args :wrap) wrap
          (getf args :event-flags) evf)
    (apply #'call-next-method tv args)))

(defmethod initialize-instance :after
    ((tv textview)
     &key))

;; No base-size change for now
(defmethod update-base-size ((tv textview))
  (redraw tv))

(defmethod (setf textview-wrap) (new-wrap (tv textview))
  (setf (slot-value tv 'wrap) new-wrap)
  (redraw tv))

(defmethod set-wrap ((tv textview) wrap)
  (setf (textview-wrap tv) wrap))

(defmethod draw ((tv textview))
  (with-slots (font text wrap width height x-align y-align padding) tv
    (with-cairo (cr tv)
      ;; Clear background
      (set-source-rgb cr (widget-background tv))
      (cairo:paint cr)
      ;; Render text
      (select-font cr font)
      (set-source-rgb cr (label-color tv))
      (layout-text cr 0 0 width height padding
                   text wrap x-align y-align))))
