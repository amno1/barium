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
   (weights :initform nil :initarg :weights :accessor pane-weights)
   ;; sash drag state:
   (idx :initform nil)
   (px :initform nil)
   (py :initform nil)))

(defmethod initialize-instance :around
    ((p pane)
     &rest args
     &key parent (sash-size 5)
       (background (get-prop-value :ui.widget.background))
       event-flags)

  (let ((bg (resolve-background background parent))
        (evf (union event-flags '(:button-press-mask
                                  :button-release-mask
                                  :button1-motion-mask))))

    (setf (getf args :sash-size) sash-size
          (getf args :background) bg
          (getf args :backing-pixel) bg
          (getf args :event-flags) evf)
    (apply #'call-next-method p args)))

(defmethod add-child ((p pane) (child widget) sash-cursor)
  (let ((*add-child-hook* nil))
    (with-slots (widgets sashes weights) p
      (when widgets
        (with-objects ()
            ((sash separator :parent p :color (widget-background p)))
          (set-cursor sash sash-cursor)
          (show sash)
          (setf sashes (nconc sashes (list sash)))))

      (show child)
      (setf widgets (nconc widgets (list child)))
      (loop while (< (length weights) (length widgets)) do
        (setf weights (nconc weights (list 1))))
      (update-size p))))

(defmethod remove-child-hook ((p pane) (child widget))
  (with-slots (widgets sashes weights) p
    (let ((idx (position child widgets)))
      (cond
        (idx
         (let ((sash (when sashes (nth (max 0 (1- idx)) sashes))))
           (setf widgets (base:remove-nth idx widgets)
                 weights (base:remove-nth idx weights))
           (when sash
             (setf sashes (remove sash sashes))
             (destroy-widget sash))
           (update-size p)))
        ((member child sashes)
         (setf sashes (remove child sashes)))))))

(defmethod on-event ((p pane) (e resize-event))
  (update-size p))

(defmethod find-sash ((p pane) x y)
  (with-slots (sashes) p
    (loop for s in sashes do
      (when (and (<= (widget-x s) x)
                 (< x (+ (widget-x s) (widget-width s)))
                 (<= (widget-y s) y)
                 (< y (+ (widget-y s) (widget-height s))))
        (return (position s sashes))))))

(defmethod on-event ((p pane) (e button-press-event))
  (with-slots (x y) e
    (let ((sidx (find-sash p x y)))
      (when sidx
        (with-slots (idx px py) p
          (setf idx sidx
                px x
                py y))))))

(defmethod on-event ((p pane) (e button-release-event))
  (with-slots (idx px py) p
    (setf idx nil
          px nil
          py nil)))

(defmethod update-weights ((p pane) idx pixels sum-pixels)
  (with-slots (sash-size sashes weights) p
    (let* ((sum-widgets (- sum-pixels (* (length sashes) sash-size)))
           (sum-weights (apply #'+ weights))
           (wpp (/ sum-weights sum-widgets))
           (w0 (nth idx weights))
           (size0 (* sum-widgets (/ w0 sum-weights)))
           (w1 (nth (1+ idx) weights))
           (size1 (* sum-widgets (/ w1 sum-weights)))
           (delta (base:clamp (- size0) pixels size1)))
      (setf (nth idx weights) (* wpp (+ size0 delta))
            (nth (1+ idx) weights) (* wpp (- size1 delta)))
      (update-size p))))


(defclass hpane (pane) ())

(defmethod on-event ((p hpane) (e motion-notify-event))
  (with-slots (x y) e
    (with-slots (weights idx px width) p
      (when px
        (update-weights p idx (- x px) width)
        (setf px x)))))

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
  (add-child p child :xc-sb-h-double-arrow))


(defclass vpane (pane) ())

(defmethod on-event ((p vpane) (e motion-notify-event))
  (with-slots (x y) e
    (with-slots (weights idx py height) p
      (when py
        (update-weights p idx (- y py) height)
        (setf py y)))))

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
  (add-child p child :xc-sb-v-double-arrow))
