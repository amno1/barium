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

(defmethod ensure-row-height ((g grid) row height)
  (let ((gr (gethash row (grid-rows g))))
    (setf (gr-base-height gr) (max height (gr-base-height gr)))))

(defmethod ensure-col-width ((g grid) col width)
  (let ((gc (gethash col (grid-cols g))))
    (setf (gc-base-width gc) (max width (gc-base-width gc)))))

(defmethod row-keys ((g grid))
  (sort (loop for v being the hash-keys of (grid-rows g) collect v) #'<))

(defmethod col-keys ((g grid))
  (sort (loop for v being the hash-keys of (grid-cols g) collect v) #'<))

(defmethod base-width ((g grid))
  (loop for gc being the hash-values of (grid-cols g)
        summing (gc-base-width gc)))

(defmethod base-height ((g grid))
  (loop for gr being the hash-values of (grid-rows g)
        summing (gr-base-height gr)))

;; Invoked after changing the grid structure (widgets, widget/row/col params)
(defmethod layout ((g grid))
  ;; reset all row base-heights and col base-widths to 0 (or set min)
  (maphash #'(lambda (rix gr)
               (declare (ignore rix))
               (setf (gr-base-height gr) (or (gr-min-height gr) 0)))
           (grid-rows g))
  (maphash #'(lambda (cix gc)
               (declare (ignore cix))
               (setf (gc-base-width gc) (or (gc-min-width gc) 0)))
           (grid-cols g))

  ;; adjust row base-heights and col base-widths to accommodate widgets
  (dolist (gw (grid-widgets g))
    (let* ((r (gw-row gw))
           (rs (gw-rowspan gw))
           (c (gw-col gw))
           (cs (gw-colspan gw))
           (min-h (truncate (/ (base-height (gw-widget gw)) rs)))
           (min-w (truncate (/ (base-width (gw-widget gw)) cs))))
      (loop for i from r below (+ r rs) do
        (ensure-row-height g i min-h))
      (loop for i from c below (+ c cs) do
        (ensure-col-width g i min-w))))

  (queue-grid-resize g))

;; Invoked after changes to the owner widget (container) geometry
(defmethod on-resize ((g grid) width height)
  ;; allocate width and height among cols and rows
  (let ((sum (loop for gc being the hash-values of (grid-cols g)
                   summing (gc-weight gc)))
        (extra (- width (base-width g))))
    (maphash #'(lambda (cix gc)
                 (declare (ignore cix))
                 (setf (gc-width gc)
                       (+ (gc-base-width gc)
                          (if (> sum 0)
                              (* extra (/ (gc-weight gc) sum))
                              0))))
             (grid-cols g)))

  (let ((sum (loop for gr being the hash-values of (grid-rows g)
                   summing (gr-weight gr)))
        (extra (- height (base-height g))))
    (maphash #'(lambda (rix gr)
                 (declare (ignore rix))
                 (setf (gr-height gr)
                       (+ (gr-base-height gr)
                          (if (> sum 0)
                              (* extra (/ (gr-weight gr) sum))
                              0))))
             (grid-rows g)))

  ;; FIXME use better algo here based on cum-weight!
  ;; compute cumulative start positions for all rows and cols
  (loop for i in (row-keys g)
        and y = 0 then (+ y (gr-height (gethash i (grid-rows g))))
        do (setf (gr-y (gethash i (grid-rows g))) y))
  (loop for i in (col-keys g)
        and x = 0 then (+ x (gc-width (gethash i (grid-cols g))))
        do (setf (gc-x (gethash i (grid-cols g))) x))

  ;; set last row height and col width for perfect fit (combat rounding errors)
  (when (grid-widgets g)
    (let* ((rix (car (last (row-keys g))))
           (cix (car (last (col-keys g))))
           (r (gethash rix (grid-rows g)))
           (c (gethash cix (grid-cols g))))
      (setf (gr-height r) (- height (gr-y r))
            (gc-width c) (- width (gc-x c)))))

  ;; compute and set geometry of each widget
  (dolist (gw (grid-widgets g))
    (let* ((r (gw-row gw))
           (rs (gw-rowspan gw))
           (c (gw-col gw))
           (cs (gw-colspan gw))
           (x (gc-x (gethash c (grid-cols g))))
           (y (gr-y (gethash r (grid-rows g))))
           (width (loop for i from c below (+ c cs)
                        summing (gc-width (gethash i (grid-cols g))) into total
                        finally (return total)))
           (height (loop for i from r below (+ r rs)
                         summing (gr-height (gethash i (grid-rows g))) into total
                         finally (return total)))
           (widget (gw-widget gw)))
      (setf (slot-value widget 'req-x) (truncate x)
            (slot-value widget 'req-y) (truncate y)
            (slot-value widget 'req-width) (truncate width)
            (slot-value widget 'req-height) (truncate height))
      (queue-set-geometry widget))))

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
      (unless (gethash i (grid-rows g))
        (setf (gethash i (grid-rows g)) (make-grid-row))))
    (loop for i from col below (+ col colspan) do
      (unless (gethash i (grid-cols g))
        (setf (gethash i (grid-cols g)) (make-grid-col))))

    ;; listen to widget's base size changes and update layout
    (flet ((do-layout (wi ev pa cd)
             (declare (ignore wi ev pa cd))
             (queue-grid-layout g)))
      (bind widget :base-width-changed #'do-layout)
      (bind widget :base-height-changed #'do-layout))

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
         (gr (or (gethash row (grid-rows g)) (make-grid-row))))
    (setf (gr-weight gr) weight
          (gr-min-height gr) min-size
          (gr-pad-top gr) (or pad-top pad 0)
          (gr-pad-bottom gr) (or pad-bottom pad 0)
          (gethash row (grid-rows g)) gr)
    (queue-grid-layout g)))

(defun grid-col-configure (widget col
                           &key weight min-size pad pad-left pad-right)
  (let* ((g (grid widget))
         (gc (or (gethash col (grid-cols g)) (make-grid-col))))
    (setf (gc-weight gc) weight
          (gc-min-width gc) min-size
          (gc-pad-left gc) (or pad-left pad 0)
          (gc-pad-right gc) (or pad-right pad 0)
          (gethash col (grid-cols g)) gc)
    (queue-grid-layout g)))
