;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; The separator is a purely decorative widget.
;; Currently it is used exclusively in menus. It could get fancier
;; with a `style' slot, perhaps correlating with the `border-relief'
;; of `draw-border', assuming the direction (horizontal/vertical)
;; based on its geometry.

(defclass separator (canvas)
  ((color :initarg :color)))

(defmethod initialize-instance :around
    ((s separator)
     &rest args
     &key parent (background :inherit)
       (color (get-prop-value :ui.widget.background)))

  (setf (getf args :color) color
        (getf args :background) (resolve-background background parent))
  (apply #'call-next-method s args))

(defmethod draw ((s separator))
  (with-slots (color width height) s
    (with-cairo (cr s)
      ;; Clear background
      (set-source-rgb cr color)
      (cairo:paint cr))))
