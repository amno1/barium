(in-package #:barium)

(defclass label (widget)
  ((font :initarg :font :accessor label-font)
   (text :initarg :text :accessor label-text)))

(defmethod print-slots ((l label) stream)
  (call-next-method)
  (with-slots (text) l
      (format stream " TEXT=~S" text)))

(defmethod initialize-instance :around
    ((l label)
     &key parent (x 0) (y 0) width height font (text "label")
       background)

  (let ((base-width (text-width text))
        (base-height (text-height text)))
    (call-next-method l :parent parent
                        :x x :y y
                        :base-width base-width :base-height base-height
                        :req-width width :req-height height
                        :background background
                        :event-flags '(:structure-notify
                                       :exposure
                                       :enter-window
                                       :leave-window))
    (setf (label-font l) (if font
                             (xlib:open-font (context-dpy *context*) font)
                             (context-font *context*))
          (label-text l) text)))

(defmethod (setf label-text) (new-text (l label))
  (setf (slot-value l 'text) new-text
        (base-width l) (text-width new-text)
        (base-height l) (text-height new-text))
  (queue-redraw l))
;; FIXME need some mechanism to notify interested parties that some property
;; has changed -- in this case, if label is added to a grid, the grid would
;; subscribe to the label's base-width-changed and base-height-changed events
;; and redo its layout

(defmethod set-text ((l label) text)
  (setf (label-text l) text))

(defmethod set-font ((l label) font-name)
  (setf (label-font l) (xlib:open-font (context-dpy *context*) font-name)))

(defmethod draw ((l label))
  (let* ((xwid (widget-xwin l))
         (area-color (widget-background l))
         (area-gc (xlib:create-gcontext
                   :drawable (context-root *context*)
                   :font (xlib:font-id (context-font *context*))
                   :foreground area-color))
         (text-gc (xlib:create-gcontext
                   :drawable (context-root *context*)
                   :font (xlib:font-id (label-font l))
                   :foreground #x000000
                   :background area-color))
         (text (label-text l)))
    (xlib:draw-rectangle xwid area-gc
                         0 0 (widget-width l) (widget-height l) t)
    (xlib:draw-glyphs (widget-xwin l) text-gc 0 +text-baseline+ text)))
