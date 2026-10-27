;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defstruct (grid-widget (:conc-name gw-))
  widget row col rowspan colspan aspect
  pad-left pad-right pad-top pad-bottom
  margin-left margin-right margin-top margin-bottom)

(defstruct (grid-row (:conc-name gr-))
  (weight 0) (base-height 0) (min-height 0) (height 0)
  pad-top pad-bottom pad-y pad
  margin-top margin-bottom margin-y margin
  (y 0))

(defstruct (grid-col (:conc-name gc-))
  (weight 0) (base-width 0) (min-width 0) (width 0)
  pad-left pad-right pad-x pad
  margin-left margin-right margin-x margin
  (x 0))

(defclass grid (hscrollable vscrollable)
  ((owner :initarg :owner :accessor grid-owner)
   (widgets :initform nil :accessor grid-widgets)
   (aspect-widgets :initform nil :accessor grid-aspect-widgets)
   (rows :initform (make-hash-table) :accessor grid-rows)
   (cols :initform (make-hash-table) :accessor grid-cols)))

(defun gw-width (gw)
  (with-slots (widget pad-left pad-right margin-left margin-right) gw
    (+ (base-width widget) pad-left margin-left pad-right margin-right)))

(defun gw-height (gw)
  (with-slots (widget pad-top pad-bottom margin-top margin-bottom) gw
    (+ (base-height widget) pad-top margin-top pad-bottom margin-bottom)))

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
      `(loop for i being the hash-keys of (grid-rows ,g)
             for ,gr = (get-row ,g i) then (get-row ,g i)
             ,@body)))

(defmacro grid-for-cols ((gc g &optional c cs) &body body)
  (if c
      (if cs
          `(loop for i from ,c below (+ ,c ,cs)
                 for ,gc = (get-col ,g i) then (get-col ,g i)
                 ,@body)
          `(let ((,gc (get-col ,g ,c)))
             ,@body))
      `(loop for i being the hash-keys of (grid-cols ,g)
             for ,gc = (get-col ,g i) then (get-col ,g i)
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
  (let* ((sum0 (grid-for-rows (gr g r rs) summing (gr-weight gr)))
         (sum (if (= sum0 0) rs sum0)))
    (grid-for-rows (gr g r rs) do
      (let ((weight (if (= sum0 0) 1 (gr-weight gr))))
        (incf (gr-base-height gr) (proportion extra sum weight))))))

(defmethod alloc-base-width ((g grid) c cs extra)
  (let* ((sum0 (grid-for-cols (gc g c cs) summing (gc-weight gc)))
         (sum (if (= sum0 0) cs sum0)))
    (grid-for-cols (gc g c cs) do
      (let ((weight (if (= sum0 0) 1 (gc-weight gc))))
        (incf (gc-base-width gc) (proportion extra sum weight))))))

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

(defmethod realloc-height ((g grid) r rs amount)
  "Take `amount' height away from the rows [r,r+rs) and reallocate to others"
  (let ((sum-in (grid-for-rows (gr g)
                  when (and (<= r i) (< i (+ r rs))) sum (gr-weight gr)))
        (sum-out (grid-for-rows (gr g)
                   when (or (< i r) (<= (+ r rs) i)) sum (gr-weight gr))))
    (when (and (< 0 amount) (< 0 sum-in) (< 0 sum-out))
      ;; distribute -amount among the inner rows
      (grid-for-rows (gr g)
        when (and (<= r i) (< i (+ r rs))) do
        (decf (gr-height gr) (proportion amount sum-in (gr-weight gr))))
      ;; distribute amount among the outer rows
      (grid-for-rows (gr g)
        when (or (< i r) (<= (+ r rs) i)) do
        (incf (gr-height gr) (proportion amount sum-out (gr-weight gr)))))))

(defmethod realloc-width ((g grid) c cs amount)
  "Take `amount' width away from the cols[c,c+cs) and reallocate to others"
  (let ((sum-in (grid-for-cols (gc g)
                  when (and (<= c i) (< i (+ c cs))) sum (gc-weight gc)))
        (sum-out (grid-for-cols (gc g)
                   when (or (< i c) (<= (+ c cs) i)) sum (gc-weight gc))))
    (when (and (< 0 amount) (< 0 sum-in) (< 0 sum-out))
      ;; distribute -amount among the inner cols
      (grid-for-cols (gc g)
        when (and (<= c i) (< i (+ c cs))) do
        (decf (gc-width gc) (proportion amount sum-in (gc-weight gc))))
      ;; distribute amount among the outer cols
      (grid-for-cols (gc g)
        when (or (< i c) (<= (+ c cs) i)) do
        (incf (gc-width gc) (proportion amount sum-out (gc-weight gc)))))))

;; Invoked after changing the grid structure (widgets, widget/row/col params)
(defmethod layout ((g grid))
  ;; shortcut unless there is actual work to do
  (unless (and (widget-xwin (grid-owner g)) (grid-widgets g))
    (return-from layout))

  ;; reset all row base-heights and col base-widths to 0 (or set min)
  (grid-for-cols (gc g) do
    (setf (gc-base-width gc) (or (gc-min-width gc) 0)))
  (grid-for-rows (gr g) do
    (setf (gr-base-height gr) (or (gr-min-height gr) 0)))

  ;; adjust row base-heights and col base-widths to accommodate widgets
  ;; first pass: adjust for widgets with no row/col span
  (dolist (gw (grid-widgets g))
    (with-slots ((r row) (rs rowspan) (c col) (cs colspan)) gw
      (when (= rs 1)
        (ensure-row-height g r (gw-height gw)))
      (when (= cs 1)
        (ensure-col-width g c (gw-width gw)))))

  ;; second pass: adjust for spanning widgets
  (dolist (gw (grid-widgets g))
    (with-slots ((r row) (rs rowspan) (c col) (cs colspan) widget) gw
      (let* ((bw (gw-width gw))
             (bh (gw-height gw)))
        (when (> rs 1)
          (let ((total-height (grid-for-rows (gr g r rs)
                                summing (gr-base-height gr))))
            (when (> bh total-height)
              (alloc-base-height g r rs (- bh total-height)))))
        (when (> cs 1)
          (let ((total-width (grid-for-cols (gc g c cs)
                               summing (gc-base-width gc))))
            (when (> bw total-width)
              (alloc-base-width g c cs (- bw total-width))))))))

  (with-slots (owner) g
    (set-base-size owner (base-width g) (base-height g)))
  (queue-grid-resize g))

(defmethod set-x-scroll :after ((g grid) x-scroll)
  (queue-grid-resize g))

(defmethod set-y-scroll :after ((g grid) y-scroll)
  (queue-grid-resize g))

(defmethod aspect-solver ((g grid))
  (with-slots (aspect-widgets) g
    (let ((mserr 1.0e6)
          (steps 0))
      (loop until (or (<= mserr 1.0e-6) (>= steps 15)) do
        (incf steps)
        (setf mserr 0.0)
        (dolist (gw aspect-widgets)
          (with-slots ((r row) (rs rowspan) (c col) (cs colspan) aspect) gw
            (let* ((pre-w (grid-for-cols (gc g c cs) summing (gc-width gc)))
                   (pre-h (grid-for-rows (gr g r rs) summing (gr-height gr)))
                   (pre-aspect (/ pre-w pre-h)))
              (if (< aspect pre-aspect)
                  (realloc-width g c cs (- pre-w (* pre-h aspect)))
                  (realloc-height g r rs (- pre-h (/ pre-w aspect)))))))
        (dolist (gw aspect-widgets)
          (with-slots ((r row) (rs rowspan) (c col) (cs colspan) aspect) gw
            (let* ((post-w (grid-for-cols (gc g c cs) summing (gc-width gc)))
                   (post-h (grid-for-rows (gr g r rs) summing (gr-height gr)))
                   (post-aspect (/ post-w post-h)))
              (incf mserr (expt (/ (abs (- post-aspect aspect)) aspect) 2)))))
        (setf mserr (/ mserr (length aspect-widgets))))
      ;;(format t "steps=~A mserr: ~A~%" steps mserr)
      )))

;; Invoked after changes to the owner widget (container) geometry
(defmethod on-event ((g grid) (e resize-event))
  (with-slots (x-scroll y-scroll) g
    (with-slots (width height) e
      ;; allocate extra width and height among cols and rows
      (alloc-width g (+ width x-scroll (- (base-width g))))
      (alloc-height g (+ height y-scroll (- (base-height g))))
      (when (grid-aspect-widgets g)
        (aspect-solver g))

      ;; compute cumulative start positions for all rows and cols
      (loop for i in (row-keys g)
            and y = 0 then (+ y (gr-height (get-row g i)))
            do (setf (gr-y (get-row g i)) (round y)))
      (loop for i in (col-keys g)
            and x = 0 then (+ x (gc-width (get-col g i)))
            do (setf (gc-x (get-col g i)) (round x)))

      ;; back-annotate coords into exact dimensions
      (let ((rk (row-keys g)))
        (loop for row in rk
              for next-row in (cdr rk)
              do (setf (gr-height (get-row g row))
                       (- (gr-y (get-row g next-row))
                          (gr-y (get-row g row))))))
      (let ((ck (col-keys g)))
        (loop for col in ck
              for next-col in (cdr ck)
              do (setf (gc-width (get-col g col))
                       (- (gc-x (get-col g next-col))
                          (gc-x (get-col g col))))))

      ;; compute and set geometry of each widget
      (dolist (gw (grid-widgets g))
        (with-slots ((r row) (rs rowspan) (c col) (cs colspan) widget
                     margin-left margin-right margin-top margin-bottom) gw
          (let* ((x (gc-x (get-col g c)))
                 (y (gr-y (get-row g r)))
                 (width (grid-for-cols (gc g c cs) summing (gc-width gc)))
                 (height (grid-for-rows (gr g r rs) summing (gr-height gr))))
            (setf (slot-value widget 'req-x) (+ x margin-left (- x-scroll))
                  (slot-value widget 'req-y) (+ y margin-top (- y-scroll))
                  (slot-value widget 'req-width) (- width margin-left margin-right)
                  (slot-value widget 'req-height) (- height margin-top margin-bottom))
            (queue-set-geometry widget)))))))

;; API
(defun grid-attach (widget row col
                    &key (rowspan 1) (colspan 1) aspect
                      pad pad-x pad-y pad-left pad-right pad-top pad-bottom
                      margin margin-x margin-y margin-left margin-right
                      margin-top margin-bottom)

  (let ((g (grid (widget-parent widget))))
    ;; ensure that the corresponding row and column objects exist in the grid
    (loop for i from row below (+ row rowspan) do
      (unless (get-row g i)
        (setf (get-row g i) (make-grid-row))))
    (loop for i from col below (+ col colspan) do
      (unless (get-col g i)
        (setf (get-col g i) (make-grid-col))))

    (let* ((gr (get-row g row))
           (gc (get-col g col))
           (grsp (get-row g (+ row (1- rowspan))))
           (gcsp (get-col g (+ col (1- colspan))))
           (gw (make-grid-widget
                :widget widget
                :row row
                :col col
                :rowspan rowspan
                :colspan colspan
                :aspect aspect
                :pad-left (or pad-left (gc-pad-left gc)
                              pad-x (gc-pad-x gc)
                              pad (gr-pad gr) (gc-pad gc) 0)
                :pad-right (or pad-right (gc-pad-right gcsp)
                               pad-x (gc-pad-x gcsp)
                               pad (gr-pad grsp) (gc-pad gcsp) 0)
                :pad-top (or pad-top (gr-pad-top gr)
                             pad-y (gr-pad-y gr)
                             pad (gr-pad gr) (gc-pad gc) 0)
                :pad-bottom (or pad-bottom (gr-pad-bottom grsp)
                                pad-y (gr-pad-y grsp)
                                pad (gr-pad grsp) (gc-pad gcsp) 0)
                :margin-left (or margin-left (gc-margin-left gc)
                                 margin-x (gc-margin-x gc)
                                 margin (gr-margin gr) (gc-margin gc) 0)
                :margin-right (or margin-right (gc-margin-right gcsp)
                                  margin-x (gc-margin-x gcsp)
                                  margin (gr-margin grsp) (gc-margin gcsp) 0)
                :margin-top (or margin-top (gr-margin-top gr)
                                margin-y (gr-margin-y gr)
                                margin (gr-margin gr) (gc-margin gc) 0)
                :margin-bottom (or margin-bottom (gr-margin-bottom grsp)
                                   margin-y (gr-margin-y grsp)
                                   margin (gr-margin grsp) (gc-margin gcsp) 0))))

      (push gw (grid-widgets g))
      (when aspect
        (push gw (grid-aspect-widgets g)))

      ;; listen to widget's base size changes and update layout
      (with-signal widget :base-width-changed (queue-grid-layout g))
      (with-signal widget :base-height-changed (queue-grid-layout g))

      (queue-grid-layout g))))

(defun grid-detach (widget)
  (let ((g (grid (widget-parent widget))))
    (with-slots (widgets aspect-widgets) g
      (setf widgets (delete widget widgets :key #'gw-widget)
            aspect-widgets (delete widget aspect-widgets :key #'gw-widget))
      (queue-grid-layout g))))

(defun grid-configure (widget
                       &key rowspan colspan
                         pad pad-x pad-y pad-left pad-right pad-top pad-bottom
                         margin margin-x margin-y margin-left margin-right
                         margin-top margin-bottom)
  (error 'not-yet-implemented :feature 'grid-configure))

(defun grid-row-configure (widget row
                           &key weight min-size
                             (pad nil pad-p) (pad-y nil pad-y-p)
                             (pad-top nil pad-top-p) (pad-bottom nil pad-bottom-p)
                             (margin nil margin-p) (margin-y nil margin-y-p)
                             (margin-top nil margin-top-p)
                             (margin-bottom nil margin-bottom-p))
  (let* ((g (grid widget))
         (gr (or (get-row g row) (make-grid-row))))
    (setf (gr-weight gr) (or weight (gr-weight gr))
          (gr-min-height gr) (or min-size (gr-min-height gr))
          (get-row g row) gr)
    (when pad-top-p (setf (gr-pad-top gr) pad-top))
    (when pad-bottom-p (setf (gr-pad-bottom gr) pad-bottom))
    (when pad-y-p (setf (gr-pad-y gr) pad-y))
    (when pad-p (setf (gr-pad gr) pad))
    (when margin-top-p (setf (gr-margin-top gr) margin-top))
    (when margin-bottom-p (setf (gr-margin-bottom gr) margin-bottom))
    (when margin-y-p (setf (gr-margin-y gr) margin-y))
    (when margin-p (setf (gr-margin gr) margin))
    (queue-grid-layout g)))

(defun grid-col-configure (widget col
                           &key weight min-size
                             (pad nil pad-p) (pad-x nil pad-x-p)
                             (pad-left nil pad-left-p) (pad-right nil pad-right-p)
                             (margin nil margin-p) (margin-x nil margin-x-p)
                             (margin-left nil margin-left-p)
                             (margin-right nil margin-right-p))
  (let* ((g (grid widget))
         (gc (or (get-col g col) (make-grid-col))))
    (setf (gc-weight gc) (or weight (gc-weight gc))
          (gc-min-width gc) (or min-size (gc-min-width gc))
          (get-col g col) gc)
    (when pad-left-p (setf (gc-pad-left gc) pad-left))
    (when pad-right-p (setf (gc-pad-right gc) pad-right))
    (when pad-x-p (setf (gc-pad-x gc) pad-x))
    (when pad-p (setf (gc-pad gc) pad))
    (when margin-left-p (setf (gc-margin-left gc) margin-left))
    (when margin-right-p (setf (gc-margin-right gc) margin-right))
    (when margin-x-p (setf (gc-margin-x gc) margin-x))
    (when margin-p (setf (gc-margin gc) margin))
    (queue-grid-layout g)))

(defun grid-row-configure-all (widget &rest args)
  (let ((g (grid widget)))
    (loop for i in (row-keys g) do
      (apply #'grid-row-configure widget i args))))

(defun grid-col-configure-all (widget &rest args)
  (let ((g (grid widget)))
    (loop for i in (col-keys g) do
      (apply #'grid-col-configure widget i args))))

(defmacro grid-pack (widget dir size &rest ws)
  (declare (ignorable widget)) ;; FIXME check that each w is a child of widget
  (labels ((get-span (w)
             (if (atom w)
                 1
                 (let* ((span (if (eq dir :columns) :colspan :rowspan))
                        (opps (if (eq dir :columns) :rowspan :colspan))
                        (p (position span w)))
                   (when (position opps w)
                     (error "When packing ~A, widget span unsupported for ~A"
                            dir w))
                   (if p
                       (nth (1+ p) w)
                       1))))
           (next-cell (cell w)
             (let* ((span (get-span w))
                    (row (car cell))
                    (col (cdr cell)))
               (cond
                 ((eq dir :rows)
                  (if (> (+ row span) size)
                      (cons 1 (1+ col))
                      (cons (+ row span) col)))
                 ((eq dir :columns)
                  (if (> (+ col span) size)
                      (cons (1+ row) 1)
                      (cons row (+ col span))))
                 (t (error "Illegal packing dir ~A" dir))))))
    `(progn
       ,@(loop for w in ws
               and cell = (cons 1 1) then (next-cell cell w)
               unless (eq :skip w)
                 if (atom w)
                   collect `(grid-attach ,w ,(car cell) ,(cdr cell))
               else
                 collect `(grid-attach ,(car w) ,(car cell) ,(cdr cell)
                                       ,@(cdr w))))))
