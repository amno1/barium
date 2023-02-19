(in-package #:barium)

(defclass gl-area (widget)
  ((fb :initarg :fb :accessor gl-fb)
   (ctx :initarg :ctx :accessor gl-ctx)
   (drawable :initarg :drawable :accessor gl-drawable)))

(defvar *visual-attrs*
  '(:x-renderable t
    :drawable-type :window-bit
    :render-type :rgba-bit
    :x-visual-type :true-color
    :double-buffer t
    :red-size 8
    :green-size 8
    :blue-size 8))

(defmethod initialize-instance :around
    ((gl gl-area)
     &rest args
     &key (x 0) (y 0) width height (visual-attrs *visual-attrs*)
       (event-flags '(:structure-notify
                      :exposure
                      :enter-window
                      :leave-window
                      :focus-change
                      :key-press
                      :key-release
                      :button-press
                      :button-release)))

  (let* ((base-width (or width 16))
         (base-height (or height 16))
         (dpy (context-dpy *context*))
         (fb (glx:choose-fbconfig (context-scr *context*) visual-attrs))
         (visual (glx:get-visualid-from-fbconfig dpy fb))
         (cmap (xlib:create-colormap visual (context-root *context*)))
         (ctx (glx::create-new-context dpy fb nil t)))

    (setf (getf args :x) (resolve-x x base-width)
          (getf args :y) (resolve-y y base-height)
          (getf args :base-width) base-width
          (getf args :base-height) base-height
          (getf args :req-width) width
          (getf args :req-height) height
          (getf args :event-flags) event-flags
          (getf args :fb) fb
          (getf args :depth) 24
          (getf args :visual) visual
          (getf args :colormap) cmap
          (getf args :ctx) ctx)
    (apply #'call-next-method (cons gl args))))

(defmethod initialize-instance :after
    ((gl gl-area)
     &key fb)

  (let ((dpy (context-dpy *context*)))
    (setf (gl-drawable gl) (glx:create-glx-window dpy fb (widget-xwin gl)))))

(defmethod gl-make-current ((gl gl-area))
  (when (widget-mapped gl)
    (glx:make-context-current (gl-drawable gl) (gl-drawable gl) (gl-ctx gl))))

(defmethod gl-swap-buffers ((gl gl-area))
  (when (widget-mapped gl)
    (glx:swap-buffers (context-dpy *context*) (gl-drawable gl))))

(defmethod on-map-notify ((gl gl-area) params)
  (call-next-method)
  (gl-make-current gl))

(defmethod %destroy ((gl gl-area))
  (glx:destroy-glx-window (gl-drawable gl))
  (glx:destroy-context (gl-ctx gl) (context-dpy *context*))
  (call-next-method))
