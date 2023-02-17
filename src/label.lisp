(in-package #:barium)

(defclass label (widget)
  ((font :initarg :font :accessor label-font)
   (xft-draw :initarg :xft-draw :accessor xft-draw)
   (text-extents :initarg :text-extents :accessor text-extents)
   (text :initarg :text :accessor label-text)))

(defmethod print-slots ((l label) stream)
  (call-next-method)
  (with-slots (text) l
      (format stream " TEXT=~S" text)))

(defmethod initialize-instance :around
    ((l label)
     &key parent (x 0) (y 0) width height font (text "label")
       background)

  (let* ((xft-font (get-xft-font font))
         (tex (xft-text-extents xft-font text)))
    (call-next-method l :parent parent
                        :x x :y y
                        :base-width (max 1 (getf tex :width))
                        :base-height (max 1 (getf tex :height))
                        :req-width width :req-height height
                        :background background
                        :event-flags '(:structure-notify
                                       :exposure
                                       :enter-window
                                       :leave-window))
    (setf (slot-value l 'font) xft-font
          (xft-draw l) (xft-draw-create (widget-xwin l))
          (text-extents l) tex
          (label-text l) text)))

(defmethod (setf label-text) (new-text (l label))
  (setf (slot-value l 'text) new-text
        (text-extents l) (xft-text-extents (label-font l) new-text)
        (base-width l) (getf (text-extents l) :width)
        (base-height l) (getf (text-extents l) :height))
  (queue-redraw l))

(defmethod set-text ((l label) text)
  (setf (label-text l) text))

(defmethod (setf label-font) (new-font (l label))
  (setf (slot-value l 'font) (get-xft-font new-font)
        (text-extents l) (xft-text-extents (label-font l) (label-text l))
        (base-width l) (getf (text-extents l) :width)
        (base-height l) (getf (text-extents l) :height))
  (queue-redraw l))

(defmethod set-font ((l label) font)
  (setf (label-font l) font))

(defmethod draw ((l label))
  (let* ((area-color (widget-background l))
         (text (label-text l))
         (text-x (text-x (widget-width l) (text-extents l) :left))
         (text-y (text-y (widget-height l) (text-extents l) :center)))
    (xft-draw-rect (xft-draw l) area-color
                   0 0 (widget-width l) (widget-height l))
    (xft-draw-string (xft-draw l) (label-font l) #x000000
                     text-x text-y text)))
