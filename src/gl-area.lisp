(in-package #:barium)

(defclass gl-area (widget)
  ((ctx :accessor gl-ctx)
   (drawable :accessor gl-drawable)))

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
     &key parent (x 0) (y 0) width height background
       (visual-attrs *visual-attrs*))

  (let* ((base-width (or width 16))
         (base-height (or height 16))
         (dpy (context-dpy *context*))
         (fb (glx:choose-fbconfig (context-scr *context*) visual-attrs))
         (visual (glx:get-visualid-from-fbconfig dpy fb))
         (cmap (xlib:create-colormap visual (context-root *context*)))
         (ctx (glx::create-new-context dpy fb nil t)))
    (call-next-method gl :parent parent
                         :x x :y y
                         :base-width base-width :base-height base-height
                         :req-width width :req-height height
                         :background background
                         :depth 24 :visual visual :colormap cmap
                         :event-flags '(:structure-notify
                                        :exposure
                                        :enter-window
                                        :leave-window
                                        :focus-change
                                        :key-press
                                        :key-release
                                        :button-press
                                        :button-release))
    (let* ((drawable (glx:create-glx-window dpy fb (widget-xwin gl))))
      (setf (gl-ctx gl) ctx
            (gl-drawable gl) drawable))))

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
