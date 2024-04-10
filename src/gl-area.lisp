(in-package #:barium)

(defclass gl-area (widget refresher)
  ((vi :initarg :vi :accessor gl-vi)
   (ctx :initarg :ctx :accessor gl-ctx)
   (drawable :initarg :drawable :accessor gl-drawable)))

(defmethod initialize-instance :around
    ((gl gl-area)
     &rest args
     &key (x 0) (y 0) width height
       (event-flags '(:structure-notify-mask
                      :exposure-mask
                      :enter-window-mask
                      :leave-window-mask
                      :focus-change-mask
                      :key-press-mask
                      :key-release-mask
                      :button-press-mask
                      :button-release-mask)))

  (let* ((base-width (or width 16))
         (base-height (or height 16))
         (dpy (context-dpy *context*))
         (root (context-root *context*))
         (vi (glx:choose-visual
              dpy 0 (list :rgba t :depth-size 24 :double-buffer t))))
    (multiple-value-bind (visual depth) (xlib:visual-info-decompose vi)
      (let ((cmap (xlib:create-colormap dpy root visual :alloc-none)))
        (setf (getf args :x) (resolve-x x base-width)
              (getf args :y) (resolve-y y base-height)
              (getf args :base-width) base-width
              (getf args :base-height) base-height
              (getf args :req-width) width
              (getf args :req-height) height
              (getf args :event-flags) event-flags
              (getf args :vi) vi
              (getf args :depth) depth
              (getf args :visual) visual
              (getf args :colormap) cmap)
        (apply #'call-next-method gl args)))))

(defmethod initialize-instance :after
    ((gl gl-area)
     &key vi)

  (let ((dpy (context-dpy *context*)))
    (setf (gl-ctx gl) (glx:create-context dpy vi))))

(defmethod gl-make-current ((gl gl-area))
  (when (and (widget-xwin gl) (widget-mapped gl))
    (glx:make-current (context-dpy *context*) (widget-xwin gl) (gl-ctx gl))))

(defmethod gl-swap-buffers ((gl gl-area))
  (when (and (widget-xwin gl) (widget-mapped gl))
    (glx:swap-buffers (context-dpy *context*) (widget-xwin gl))))

(defmethod on-event ((gl gl-area) (e map-notify-event))
  (call-next-method)
  (gl-make-current gl))

(defmethod on-event :before ((gl gl-area) (e resize-event))
  (gl-make-current gl))

(defmethod draw :before ((gl gl-area))
  (gl-make-current gl))

(defmethod draw :after ((gl gl-area))
  (gl-swap-buffers gl))

(defmethod refresh :before ((gl gl-area))
  (gl-make-current gl))

(defmethod destroy :before ((gl gl-area))
  (glx:release-context (context-dpy *context*))
  (glx:destroy-context (context-dpy *context*) (gl-ctx gl)))
