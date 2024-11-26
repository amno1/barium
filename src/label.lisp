(in-package #:barium)

(defclass label (canvas)
  ((font :initarg :font :accessor label-font)
   (color :initarg :color :accessor label-color)
   (text :initarg :text :accessor label-text)
   (padding :initarg :padding :accessor label-padding)
   (x-align :initarg :x-align :accessor x-align)
   (y-align :initarg :y-align :accessor y-align)))

(defmethod print-slots :after ((l label) stream)
  (with-slots (text) l
    (format stream " TEXT=~S" text)))

(defmethod initialize-instance :around
    ((l label)
     &rest args
     &key (x 0) (y 0) (font (make-font))
       (color #x000000) (text "label") (padding 0)
       (base-width 1) (base-height 1) (x-align :left) (y-align :middle)
       (event-flags '(:structure-notify-mask
                      :exposure-mask
                      :enter-window-mask
                      :leave-window-mask)))

  (setf (getf args :x) x
        (getf args :y) y
        (getf args :base-width) base-width
        (getf args :base-height) base-height
        (getf args :event-flags) event-flags
        (getf args :font) font
        (getf args :color) color
        (getf args :text) text
        (getf args :padding) padding
        (getf args :x-align) x-align
        (getf args :y-align) y-align)
  (apply #'call-next-method l args))

(defmethod initialize-instance :after
    ((l label)
     &key)
  (update-base-size l))

(defmethod update-base-size (l)
  (with-slots (font text padding) l
    (with-cairo (cr l)
      (select-font cr font)
      (let ((tex (cairo:text-extents cr text)))
        (cairo:with-text-extents ((xbr ybr width height) tex)
          (setf (base-width l) (truncate (max 1 (+ (* 2 padding) width)))
                (base-height l) (truncate (max 1 (+ (* 2 padding) height))))))))
  (redraw l))

(defmethod get-text ((l label))
  (slot-value l 'text))

(defmethod (setf label-text) (new-text (l label))
  (setf (slot-value l 'text) new-text)
  (update-base-size l))

(defmethod set-text ((l label) text)
  (setf (label-text l) text))

(defmethod (setf label-font) (new-font (l label))
  (setf (slot-value l 'font) new-font)
  (update-base-size l))

(defmethod set-font ((l label) font)
  (setf (label-font l) font))

(defmethod (setf label-color) (new-color (l label))
  (setf (slot-value l 'color) new-color)
  (redraw l))

(defmethod set-color ((l label) color)
  (setf (label-color l) color))

(defmethod draw ((l label))
  (with-slots (font text padding) l
    (with-cairo (cr l)
      ;; Clear background
      (set-source-rgb cr (widget-background l))
      (cairo:paint cr)
      ;; Render text
      (select-font cr font)
      (let ((tex (cairo:text-extents cr text)))
        (cairo:with-text-extents ((xbr ybr width height) tex)
          (let ((text-x (text-x (widget-width l) tex (x-align l) padding))
                (text-y (text-y (widget-height l) tex (y-align l) padding)))
            (cairo:move-to cr (coerce text-x 'double-float) (coerce text-y 'double-float))
            (set-source-rgb cr (label-color l))
            (cairo:show-text cr text)))))))
