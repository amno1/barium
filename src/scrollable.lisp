;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Classes to make widgets horizontally and/or vertically scrollable.
;; These belong to scrollbar.lisp but are in a separate file to break
;; a circular load dependency, as the canvas is scrollable (inherits
;; from both hscrollable and vscrollable) and the scrollbars are
;; themselves derived from canvas.

(defclass hscrollable ()
  ((x-scroll :initform 0 :initarg :x-scroll :accessor x-scroll)))

(defmethod (setf x-scroll) (new-x-scroll (client hscrollable))
  (setf (slot-value client 'x-scroll) new-x-scroll))

(defmethod set-x-scroll ((client hscrollable) x-scroll)
  (setf (x-scroll client) x-scroll))


(defclass vscrollable ()
  ((y-scroll :initform 0 :initarg :y-scroll :accessor y-scroll)))

(defmethod (setf y-scroll) (new-y-scroll (client vscrollable))
  (setf (slot-value client 'y-scroll) new-y-scroll))

(defmethod set-y-scroll ((client vscrollable) y-scroll)
  (setf (y-scroll client) y-scroll))
