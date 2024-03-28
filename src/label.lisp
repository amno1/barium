(in-package #:barium)

(defclass label (widget)
  ((font :initarg :font :accessor label-font)
   (color :initarg :color :accessor label-color)
   (xft-draw :initarg :xft-draw :accessor label-draw)
   (text :initarg :text :accessor label-text)
   (text-extents :initarg :text-extents :accessor label-extents)
   (padding :initarg :padding :accessor label-padding)
   (x-align :initarg :x-align :accessor x-align)
   (y-align :initarg :y-align :accessor y-align)))

(defmethod print-slots :after ((l label) stream)
  (with-slots (text text-extents) l
      (format stream " TEXT=~S EXTENTS=~A" text text-extents)))

(defun label-width (tex padding)
  (max 1 (+ (* 2 padding) (getf tex :width))))

(defun label-height (tex padding)
  (max 1 (+ (* 2 padding) (getf tex :height))))

(defmethod initialize-instance :around
    ((l label)
     &rest args
     &key (x 0) (y 0) font (color #x000000) (text "label") (padding 0)
       base-width base-height (x-align :left) (y-align :middle)
       (event-flags '(:structure-notify-mask
                      :exposure-mask
                      :enter-window-mask
                      :leave-window-mask)))

  (let* ((dpy (context-dpy *context*))
         (xft-font (get-xft-font font))
         (tex (xft:text-extents dpy xft-font text)))

    (setf (getf args :x) x
          (getf args :y) y
          (getf args :base-width) (or base-width (label-width tex padding))
          (getf args :base-height) (or base-height (label-height tex padding))
          (getf args :event-flags) event-flags
          (getf args :font) xft-font
          (getf args :color) color
          (getf args :text) text
          (getf args :text-extents) tex
          (getf args :padding) padding
          (getf args :x-align) x-align
          (getf args :y-align) y-align)
    (apply #'call-next-method (cons l args))))

(defmethod initialize-instance :after
    ((l label)
     &key)

  (setf (label-draw l) (xft:draw-create (context-dpy *context*) (widget-xwin l))))

(defmethod update-metrics ((l label))
  (setf (label-extents l) (xft:text-extents (context-dpy *context*)
                                            (label-font l) (label-text l))
        (base-width l) (label-width (label-extents l) (label-padding l))
        (base-height l) (label-height (label-extents l) (label-padding l)))
  (queue-redraw l))

(defmethod get-text ((l label))
  (slot-value l 'text))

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

(defmethod (setf label-color) (new-color (l label))
  (setf (slot-value l 'color) new-color)
  (queue-redraw l))

(defmethod set-color ((l label) color)
  (setf (label-color l) color))

(defmethod draw ((l label))
  (let* ((text (label-text l))
         (text-x (text-x (widget-width l) (label-extents l) (x-align l)
                         (label-padding l)))
         (text-y (text-y (widget-height l) (label-extents l) (y-align l)
                         (label-padding l))))
    (xft:draw-rect (label-draw l) (widget-background l)
                   0 0 (widget-width l) (widget-height l))
    (xft:draw-string (label-draw l) (label-font l) (label-color l)
                     text-x text-y text)))

(defmethod %destroy ((l label))
  (xft:draw-destroy (label-draw l))
  (call-next-method))
