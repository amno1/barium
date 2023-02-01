(in-package #:barium)

(defun get-fbconfig (screen)
  (glx:choose-fbconfig screen
                       '(:render-type :rgba-bit
                         :drawable-type :window-bit
                         :double-buffer t
                         :x-renderable t
                         :red-size 4
                         :green-size 4
                         :blue-size 4)))

(defun create-colormap (dpy fbconfig root)
  (xlib:create-colormap
   (glx:get-visualid-from-fbconfig dpy fbconfig)
   root))

(defclass gl-area (widget)
  ((ctx :accessor gl-ctx)
   (drawable :accessor gl-drawable)))

(defmethod initialize-instance :around
    ((gl gl-area)
     &key parent (x 0) (y 0) width height background)

  (let* ((base-width (or width 16))
         (base-height (or height 16))
         (dpy (context-dpy *context*))
         (fbconfig (get-fbconfig (context-scr *context*)))
         (cmap (create-colormap dpy fbconfig (context-root *context*)))
         (visual (glx:get-visualid-from-fbconfig dpy fbconfig))
         (ctx (glx::create-new-context dpy fbconfig nil t)))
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
    (let ((drawable (glx:create-glx-window dpy fbconfig (widget-xwin gl))))
      (xlib:display-force-output dpy)
      (glx:make-context-current drawable drawable ctx)

      (setf (gl-ctx gl) ctx
            (gl-drawable gl) drawable))))

(defmethod gl-make-current ((gl gl-area))
  (glx:make-context-current (gl-drawable gl) (gl-drawable gl) (gl-ctx gl)))

(defmethod gl-swap-buffers ((gl gl-area))
  (glx:swap-buffers (context-dpy *context*) (gl-drawable gl)))

(defmethod %destroy ((gl gl-area))
  (glx:destroy-context (gl-ctx gl) (context-dpy *context*))
  (glx:destroy-glx-window (gl-drawable gl))
  (xlib:display-finish-output (context-dpy *context*))
  (call-next-method))
