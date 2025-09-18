;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; The pane is a horizontal or vertical stacking of widgets, with
;; in-between mouse-draggable sashes allowing the user to resize the
;; widget areas. When creating children, their :parent must be set to
;; the pane. Optionally, a list of initial weights might be supplied
;; to specify an unequal spatial subdivision.

(defclass pane (widget)
  ((sash-size :initarg :sash-size :accessor pane-sash-size)
   (widgets :initform nil :accessor pane-widgets)
   (sashes :initform nil :accessor pane-sashes)
   (weights :initform nil :initarg :weights :accessor pane-weights)))

(defmethod initialize-instance :around
    ((p pane)
     &rest args
     &key parent (sash-size 5)
       (background (get-prop-value :ui.widget.background)))

  (let ((bg (resolve-background background parent)))

    (setf (getf args :sash-size) sash-size
          (getf args :background) bg
          (getf args :backing-pixel) bg)
    (apply #'call-next-method p args)))

(defmethod on-event ((p pane) (e resize-event))
  (update-size p))

(defmethod update-weights ((p pane) orig-weights idx pixels sum-pixels)
  (with-slots (sash-size sashes weights) p
    (let* ((sum-widgets (- sum-pixels (* (length sashes) sash-size)))
           (sum-weights (apply #'+ orig-weights))
           (wpp (/ sum-weights sum-widgets))
           (w0 (nth idx orig-weights))
           (size0 (* sum-widgets (/ w0 sum-weights)))
           (w1 (nth (1+ idx) orig-weights))
           (size1 (* sum-widgets (/ w1 sum-weights)))
           (delta (clamp (- size0) pixels size1)))
      (setf (nth idx weights) (* wpp (+ size0 delta))
            (nth (1+ idx) weights) (* wpp (- size1 delta)))
      (update-size p))))


(defclass pane-separator (separator) ())

(defmethod initialize-instance :around
    ((ps pane-separator)
     &rest args
     &key event-flags)

  (let ((evf (union event-flags '(:button-press-mask
                                  :button1-motion-mask))))

    (setf (getf args :event-flags) evf)
    (apply #'call-next-method ps args)))


(defclass hpane (pane) ())

(defmethod update-size ((p hpane))
  (with-slots (width height sash-size widgets sashes weights) p
    (when widgets
      (let* ((sum-sash (* (length sashes) sash-size))
             (sum-widgets (- width sum-sash))
             (sum-weights (apply #'+ weights))
             (hs (mapcar #'(lambda (w) (round (* sum-widgets (/ w sum-weights))))
                         weights)))
        (loop for w in widgets
              for s in (append sashes '(nil))
              for h in hs
              and x = 0 then (+ x sash-size h)
              do
                 (setf (slot-value w 'req-x) x
                       (slot-value w 'req-y) 0
                       (slot-value w 'req-width) (if s h (- width x))
                       (slot-value w 'req-height) height)
                 (queue-set-geometry w)
                 (when s
                   (setf (slot-value s 'req-x) (+ x h)
                         (slot-value s 'req-y) 0
                         (slot-value s 'req-width) sash-size
                         (slot-value s 'req-height) height)
                   (queue-set-geometry s)))))))

(defmethod add-child-hook ((p hpane) (child widget))
  (let ((*add-child-hook* nil))
    (with-slots (widgets sashes weights) p
      (when widgets
        (with-objects ()
            ((sash pane-separator :parent p :color (widget-background p)))

          (let ((i (length sashes))
                px
                orig-weights)
            (with-event (sash button-press-event (x y button))
              (when (= button 1)
                (setf px x
                      orig-weights weights)))
            (with-event (sash motion-notify-event (x y))
              (update-weights p orig-weights i (- x px) (widget-width p))))
          (set-cursor sash :xc-sb-h-double-arrow)
          (show sash)
          (setf sashes (nconc sashes (list sash)))))

      (show child)
      (setf widgets (nconc widgets (list child)))
      (loop while (< (length weights) (length widgets)) do
        (setf weights (nconc weights (list 1))))
      (update-size p))))


(defclass vpane (pane) ())

(defmethod update-size ((p vpane))
  (with-slots (width height sash-size widgets sashes weights) p
    (when widgets
      (let* ((sum-sash (* (length sashes) sash-size))
             (sum-widgets (- height sum-sash))
             (sum-weights (apply #'+ weights))
             (hs (mapcar #'(lambda (w) (round (* sum-widgets (/ w sum-weights))))
                         weights)))
        (loop for w in widgets
              for s in (append sashes '(nil))
              for h in hs
              and y = 0 then (+ y sash-size h)
              do
                 (setf (slot-value w 'req-x) 0
                       (slot-value w 'req-y) y
                       (slot-value w 'req-width) width
                       (slot-value w 'req-height) (if s h (- height y)))
                 (queue-set-geometry w)
                 (when s
                   (setf (slot-value s 'req-x) 0
                         (slot-value s 'req-y) (+ y h)
                         (slot-value s 'req-width) width
                         (slot-value s 'req-height) sash-size)
                   (queue-set-geometry s)))))))

(defmethod add-child-hook ((p vpane) (child widget))
  (let ((*add-child-hook* nil))
    (with-slots (widgets sashes weights) p
      (when widgets
        (with-objects ()
            ((sash pane-separator :parent p :color (widget-background p)))

          (let ((i (length sashes))
                py
                orig-weights)
            (with-event (sash button-press-event (x y button))
              (when (= button 1)
                (setf py y
                      orig-weights weights)))
            (with-event (sash motion-notify-event (x y))
              (update-weights p orig-weights i (- y py) (widget-height p))))
          (set-cursor sash :xc-sb-v-double-arrow)
          (show sash)
          (setf sashes (nconc sashes (list sash)))))

      (show child)
      (setf widgets (nconc widgets (list child)))
      (loop while (< (length weights) (length widgets)) do
        (setf weights (nconc weights (list 1))))
      (update-size p))))
