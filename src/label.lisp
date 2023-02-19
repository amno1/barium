(in-package #:barium)

(defclass label (widget)
  ((font :initarg :font :accessor label-font)
   (xft-draw :initarg :xft-draw :accessor label-draw)
   (text :initarg :text :accessor label-text)
   (text-extents :initarg :text-extents :accessor label-extents)
   (padding :initarg :padding :accessor label-padding)))

(defmethod print-slots ((l label) stream)
  (call-next-method)
  (with-slots (text text-extents) l
      (format stream " TEXT=~S EXTENTS=~A" text text-extents)))

(defun label-width (tex padding)
  (max 1 (+ (* 2 padding) (getf tex :width))))

(defun label-height (tex padding)
  (max 1 (+ (* 2 padding) (getf tex :height))))

(defmethod initialize-instance :around
    ((l label)
     &rest args
     &key (x 0) (y 0) font (text "label") (padding 0)
       (event-flags '(:structure-notify
                      :exposure
                      :enter-window
                      :leave-window)))

  (let* ((xft-font (get-xft-font font))
         (tex (xft-text-extents xft-font text)))

    (setf (getf args :x) x
          (getf args :y) y
          (getf args :base-width) (label-width tex padding)
          (getf args :base-height) (label-height tex padding)
          (getf args :event-flags) event-flags
          (getf args :font) xft-font
          (getf args :text) text
          (getf args :text-extents) tex
          (getf args :padding) padding)
    (apply #'call-next-method (cons l args))))

(defmethod initialize-instance :after
    ((l label)
     &key)

  (setf (label-draw l) (xft-draw-create (widget-xwin l))))

(defmethod update-metrics ((l label))
  (setf (label-extents l) (xft-text-extents (label-font l) (label-text l))
        (base-width l) (label-width (label-extents l) (label-padding l))
        (base-height l) (label-height (label-extents l) (label-padding l)))
  (queue-redraw l))

(defmethod (setf label-text) (new-text (l label))
  (setf (slot-value l 'text) new-text)
  (update-metrics l))

(defmethod set-text ((l label) text)
  (setf (label-text l) text))

(defmethod (setf label-font) (new-font (l label))
  (setf (slot-value l 'font) (get-xft-font new-font))
  (update-metrics l))

(defmethod set-font ((l label) font)
  (setf (label-font l) font))

(defmethod draw ((l label))
  (let* ((area-color (widget-background l))
         (text (label-text l))
         (text-x (+ (text-x (widget-width l) (label-extents l) :left)
                    (label-padding l)))
         (text-y (text-y (widget-height l) (label-extents l) :center)))
    (xft-draw-rect (label-draw l) area-color
                   0 0 (widget-width l) (widget-height l))
    (xft-draw-string (label-draw l) (label-font l) #x000000
                     text-x text-y text)))

(defmethod %destroy ((l label))
  (xft-draw-destroy (label-draw l))
  (xft-font-close (label-font l))
  (call-next-method))
