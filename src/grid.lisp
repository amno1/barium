;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defstruct (grid-widget (:conc-name gw-))
  widget row col rowspan colspan sticky pad margin)

(defstruct (grid-row (:conc-name gr-))
  (weight 0) (base-height 0) (min-height 0) (height 0)
  (pad-top 0) (pad-bottom 0) (y 0))

(defstruct (grid-col (:conc-name gc-))
  (weight 0) (base-width 0) (min-width 0) (width 0)
  (pad-left 0) (pad-right 0) (x 0))

(defclass grid ()
  ((owner :initarg :owner :accessor grid-owner) ;; needed?
   (widgets :initform nil :accessor grid-widgets)
   (rows :initform (make-hash-table) :accessor grid-rows)
   (cols :initform (make-hash-table) :accessor grid-cols)))

(defmacro get-row (grid row)
  `(gethash ,row (grid-rows ,grid)))

(defmacro get-col (grid col)
  `(gethash ,col (grid-cols ,grid)))

(defmethod ensure-row-height ((g grid) row height)
  (let ((gr (get-row g row)))
    (setf (gr-base-height gr) (max height (gr-base-height gr)))))

(defmethod ensure-col-width ((g grid) col width)
  (let ((gc (get-col g col)))
    (setf (gc-base-width gc) (max width (gc-base-width gc)))))

(defmethod row-keys ((g grid))
  (sort (loop for v being the hash-keys of (grid-rows g) collect v) #'<))

(defmethod col-keys ((g grid))
  (sort (loop for v being the hash-keys of (grid-cols g) collect v) #'<))

(defmacro grid-for-rows ((gr g &optional r rs) &body body)
  (if r
      (if rs
          `(loop for i from ,r below (+ ,r ,rs)
                 for ,gr = (get-row ,g i) then (get-row ,g i)
                 ,@body)
          `(let ((,gr (get-row ,g ,r)))
             ,@body))
      `(loop for ,gr being the hash-values of (grid-rows ,g)
             ,@body)))

(defmacro grid-for-cols ((gc g &optional c cs) &body body)
  (if c
      (if cs
          `(loop for i from ,c below (+ ,c ,cs)
                 for ,gc = (get-col ,g i) then (get-col ,g i)
                 ,@body)
          `(let ((,gc (get-col ,g ,c)))
             ,@body))
      `(loop for ,gc being the hash-values of (grid-cols ,g)
             ,@body)))

(defmethod base-width ((g grid))
  (truncate (grid-for-cols (gc g) summing (gc-base-width gc))))

(defmethod base-height ((g grid))
  (truncate (grid-for-rows (gr g) summing (gr-base-height gr))))

(defun proportion (total-alloc sum-weights weight)
  (if (> sum-weights 0)
      (* total-alloc (/ weight sum-weights))
      0))

(defmethod alloc-base-height ((g grid) r rs extra)
  (let ((sum (grid-for-rows (gr g r rs) summing (gr-weight gr))))
    (grid-for-rows (gr g r rs) do
      (incf (gr-base-height gr) (proportion extra sum (gr-weight gr))))))

(defmethod alloc-base-width ((g grid) c cs extra)
  (let ((sum (grid-for-cols (gc g c cs) summing (gc-weight gc))))
    (grid-for-cols (gc g c cs) do
      (incf (gc-base-width gc) (proportion extra sum (gc-weight gc))))))

(defmethod alloc-height ((g grid) extra)
  (let ((sum (grid-for-rows (gr g) summing (gr-weight gr))))
    (grid-for-rows (gr g) do
      (setf (gr-height gr) (+ (gr-base-height gr)
                              (proportion extra sum (gr-weight gr)))))))

(defmethod alloc-width ((g grid) extra)
  (let ((sum (grid-for-cols (gc g) summing (gc-weight gc))))
    (grid-for-cols (gc g) do
      (setf (gc-width gc) (+ (gc-base-width gc)
                             (proportion extra sum (gc-weight gc)))))))

;; Invoked after changing the grid structure (widgets, widget/row/col params)
(defmethod layout ((g grid))
  ;; reset all row base-heights and col base-widths to 0 (or set min)
  (grid-for-cols (gc g) do
    (setf (gc-base-width gc) (or (gc-min-width gc) 0)))
  (grid-for-rows (gr g) do
    (setf (gr-base-height gr) (or (gr-min-height gr) 0)))

  ;; adjust row base-heights and col base-widths to accommodate widgets
  ;; first pass: adjust for widgets with no row/col span
  (dolist (gw (grid-widgets g))
    (let* ((r (gw-row gw))
           (rs (gw-rowspan gw))
           (c (gw-col gw))
           (cs (gw-colspan gw)))
      (when (= rs 1)
        (ensure-row-height g r (base-height (gw-widget gw))))
      (when (= cs 1)
        (ensure-col-width g c (base-width (gw-widget gw))))))

  ;; second pass: adjust for spanning widgets
  (dolist (gw (grid-widgets g))
    (let* ((r (gw-row gw))
           (rs (gw-rowspan gw))
           (c (gw-col gw))
           (cs (gw-colspan gw))
           (bw (base-width (gw-widget gw)))
           (bh (base-height (gw-widget gw))))
      (when (> rs 1)
        (let ((total-height (grid-for-rows (gr g r rs)
                              summing (gr-base-height gr))))
          (when (> bh total-height)
            (alloc-base-height g r rs (- bh total-height)))))
      (when (> cs 1)
        (let ((total-width (grid-for-cols (gc g c cs)
                             summing (gc-base-width gc))))
          (when (> bw total-width)
            (alloc-base-width g c cs (- bw total-width)))))))

  (queue-grid-resize g))

;; Invoked after changes to the owner widget (container) geometry
(defmethod on-event ((g grid) (e resize-event))
  (with-slots (width height) e
    ;; allocate extra width and height among cols and rows
    (alloc-width g (- width (base-width g)))
    (alloc-height g (- height (base-height g)))

    ;; compute cumulative start positions for all rows and cols
    (loop for i in (row-keys g)
          and y = 0 then (+ y (gr-height (get-row g i)))
          do (setf (gr-y (get-row g i)) (round y)))
    (loop for i in (col-keys g)
          and x = 0 then (+ x (gc-width (get-col g i)))
          do (setf (gc-x (get-col g i)) (round x)))

    ;; back-annotate coords into exact dimensions
    (let ((ys (loop for i in (row-keys g) collect (gr-y (get-row g i)))))
      (loop for i in (row-keys g)
            for next-y in (append (cdr ys) (list height))
            do (setf (gr-height (get-row g i))
                     (- next-y (gr-y (get-row g i))))))
    (let ((xs (loop for i in (col-keys g) collect (gc-x (get-col g i)))))
      (loop for i in (col-keys g)
            for next-x in (append (cdr xs) (list width))
            do (setf (gc-width (get-col g i))
                     (- next-x (gc-x (get-col g i))))))

    ;; compute and set geometry of each widget
    (dolist (gw (grid-widgets g))
      (let* ((r (gw-row gw))
             (rs (gw-rowspan gw))
             (c (gw-col gw))
             (cs (gw-colspan gw))
             (x (gc-x (get-col g c)))
             (y (gr-y (get-row g r)))
             (width (grid-for-cols (gc g c cs) summing (gc-width gc)))
             (height (grid-for-rows (gr g r rs) summing (gr-height gr)))
             (widget (gw-widget gw)))
        (setf (slot-value widget 'req-x) x
              (slot-value widget 'req-y) y
              (slot-value widget 'req-width) width
              (slot-value widget 'req-height) height)
        (queue-set-geometry widget)))))

;; API
(defun grid-attach (widget row col
                    &key (rowspan 1) (colspan 1) (sticky "")
                      (pad 0) pad-x pad-y
                      pad-left pad-right pad-top pad-bottom
                      (margin 0) margin-x margin-y
                      margin-left margin-right margin-top margin-bottom)
  (let* ((g (grid (widget-parent widget)))
         (pad-l (or pad-left pad-x pad))
         (pad-r (or pad-right pad-x pad))
         (pad-t (or pad-top pad-y pad))
         (pad-b (or pad-bottom pad-y pad))
         (margin-l (or margin-left margin-x margin))
         (margin-r (or margin-right margin-x margin))
         (margin-t (or margin-top margin-y margin))
         (margin-b (or margin-bottom margin-y margin))
         (gw (make-grid-widget :widget widget
                               :row row
                               :col col
                               :rowspan rowspan
                               :colspan colspan
                               :sticky sticky
                               :pad (list pad-l pad-r pad-t pad-b)
                               :margin (list margin-l margin-r margin-t margin-b))))

    (setf (grid-widgets g) (cons gw (grid-widgets g)))

    ;; ensure that the corresponding row and column objects exist in the grid
    (loop for i from row below (+ row rowspan) do
      (unless (get-row g i)
        (setf (get-row g i) (make-grid-row))))
    (loop for i from col below (+ col colspan) do
      (unless (get-col g i)
        (setf (get-col g i) (make-grid-col))))

    ;; listen to widget's base size changes and update layout
    (with-signal widget :base-width-changed (queue-grid-layout g))
    (with-signal widget :base-height-changed (queue-grid-layout g))

    (queue-grid-layout g)))

(defun grid-detach (widget)
  (error 'not-yet-implemented))

(defun grid-configure (widget
                       &key rowspan colspan sticky
                         pad pad-x pad-y pad-left pad-right pad-top pad-bottom
                         margin margin-x margin-y
                         margin-left margin-right margin-top margin-bottom)
  (error 'not-yet-implemented))

(defun grid-row-configure (widget row
                           &key weight min-size pad pad-top pad-bottom)
  (let* ((g (grid widget))
         (gr (or (get-row g row) (make-grid-row))))
    (setf (gr-weight gr) weight
          (gr-min-height gr) min-size
          (gr-pad-top gr) (or pad-top pad 0)
          (gr-pad-bottom gr) (or pad-bottom pad 0)
          (get-row g row) gr)
    (queue-grid-layout g)))

(defun grid-col-configure (widget col
                           &key weight min-size pad pad-left pad-right)
  (let* ((g (grid widget))
         (gc (or (get-col g col) (make-grid-col))))
    (setf (gc-weight gc) weight
          (gc-min-width gc) min-size
          (gc-pad-left gc) (or pad-left pad 0)
          (gc-pad-right gc) (or pad-right pad 0)
          (get-col g col) gc)
    (queue-grid-layout g)))
