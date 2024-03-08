(in-package #:barium)

(defvar *widget-table* nil)

(defclass widget ()
  ((xwin :initarg :xwin :accessor widget-xwin)
   (mapped :initform nil :accessor widget-mapped)
   (parent :initarg :parent :accessor widget-parent)
   (x :initarg :x :accessor widget-x)
   (y :initarg :y :accessor widget-y)
   (req-x :initform nil :initarg :req-x :accessor req-x)
   (req-y :initform nil :initarg :req-y :accessor req-y)
   (width :initarg :width :accessor widget-width)
   (height :initarg :height :accessor widget-height)
   (base-width :initform nil :initarg :base-width :accessor base-width)
   (base-height :initform nil :initarg :base-height :accessor base-height)
   (req-width :initform nil :initarg :req-width :accessor req-width)
   (req-height :initform nil :initarg :req-height :accessor req-height)
   (background :initarg :background :accessor widget-background)
   (listeners :initform (make-hash-table :test 'eq) :accessor listeners)))

(defmethod print-slots ((w widget) stream)
  (with-slots (xwin parent x y width height background) w
    (format stream "XWIN=~A PARENT=~A ~Ax~A at ~Ax~A BACKGROUND=~A"
            xwin parent width height x y background)))

(defmethod print-object ((w widget) stream)
  (print-unreadable-object (w stream :type t :identity t)
    (print-slots w stream)))

(defmethod initialize-instance :around
    ((w widget)
     &rest args
     &key (x 0) (y 0) req-x req-y width height base-width base-height
       background (depth 24)
       (event-flags '(:structure-notify
                      :exposure)))

  (setf (getf args :x) x
        (getf args :y) y
        (getf args :req-x) (or req-x x)
        (getf args :req-y) (or req-y y)
        (getf args :width) (or width base-width)
        (getf args :height) (or height base-height)
        (getf args :base-width) (or base-width width)
        (getf args :base-height) (or base-height height)
        (getf args :background) (or background #xd9d9d9)
        (getf args :depth) depth
        (getf args :event-flags) event-flags)
  (apply #'call-next-method (cons w args)))

(defmethod initialize-instance :after
    ((w widget)
     &key parent x y width height base-width base-height
       background depth visual colormap event-flags)
  (let ((xwid (xlib:create-window
               :parent (widget-xwin parent)
               :x x :y y
               :width (or width base-width)
               :height (or height base-height)
               :background background
               :depth depth :visual visual :colormap colormap
               :event-mask (apply #'xlib:make-event-mask event-flags))))
    (setf (widget-xwin w) xwid
          (gethash (xlib:window-id xwid) *widget-table*) w)))

;; Getters for user code for insulation from setf-able slots
(defmethod get-x ((w widget))
  (widget-x w))

(defmethod get-y ((w widget))
  (widget-y w))

(defmethod get-width ((w widget))
  (widget-width w))

(defmethod get-height ((w widget))
  (widget-height w))

;; User code calls these for managing a fixed layout, or top-level window
(defmethod move ((w widget) x y &optional relative)
  ;; anchor current width and height
  (setf (slot-value w 'req-width) (xlib:drawable-width (widget-xwin w))
        (slot-value w 'req-height) (xlib:drawable-height (widget-xwin w)))
  ;; set new origin
  (if relative
      (let ((cur-x (widget-x w))
            (cur-y (widget-y w)))
        (set-x w (+ cur-x x))
        (set-y w (+ cur-y y)))
      (progn
        (set-x w x)
        (set-y w y))))

(defmethod resize ((w widget) width height &optional relative)
  (if relative
      (let ((cur-width (widget-width w))
            (cur-height (widget-height w)))
        (set-width w (+ cur-width width))
        (set-height w (+ cur-height height)))
      (progn
        (set-width w width)
        (set-height w height))))

(defmethod set-x ((w widget) x)
  (setf (req-x w) x))

(defmethod set-y ((w widget) y)
  (setf (req-y w) y))

(defmethod set-width ((w widget) width)
  (setf (req-width w) width))

(defmethod set-height ((w widget) height)
  (setf (req-height w) height))

;; Target represents our desired (but not necessarily attained) geometry
(defmethod target-width ((w widget))
  (or (req-width w) (base-width w)))

(defmethod target-height ((w widget))
  (or (req-height w) (base-height w)))

;; Perform geometry change (triggered from event loop on queued requests)
(defmethod set-geometry ((w widget))
  (let ((xwid (widget-xwin w)))
    (when (/= (xlib:drawable-x xwid) (req-x w))
      (setf (xlib:drawable-x xwid) (max 0 (req-x w))))
    (when (/= (xlib:drawable-y xwid) (req-y w))
      (setf (xlib:drawable-y xwid) (max 0 (req-y w))))
    (when (/= (xlib:drawable-width xwid) (target-width w))
      (setf (xlib:drawable-width xwid) (max 1 (target-width w))))
    (when (/= (xlib:drawable-height xwid) (target-height w))
      (setf (xlib:drawable-height xwid) (max 1 (target-height w))))))

(defmethod (setf base-width) (new-width (w widget))
  (unless (equal (base-width w) new-width)
    (setf (slot-value w 'base-width) new-width)
    (when (/= (target-width w) (widget-width w))
      (queue-set-geometry w))
    (emit w :base-width-changed (list new-width))))

(defmethod (setf base-height) (new-height (w widget))
  (unless (equal (base-height w) new-height)
    (setf (slot-value w 'base-height) new-height)
    (when (/= (target-height w) (widget-height w))
      (queue-set-geometry w))
    (emit w :base-height-changed (list new-height))))

(defmethod (setf req-width) (new-width (w widget))
  (setf (slot-value w 'req-width) new-width)
  (when (/= (target-width w) (widget-width w))
    (queue-set-geometry w)))

(defmethod (setf req-height) (new-height (w widget))
  (setf (slot-value w 'req-height) new-height)
  (when (/= (target-height w) (widget-height w))
    (queue-set-geometry w)))

(defmethod (setf req-x) (new-x (w widget))
  (setf (slot-value w 'req-x) new-x)
  (when (/= new-x (widget-x w))
    (queue-set-geometry w)))

(defmethod (setf req-y) (new-y (w widget))
  (setf (slot-value w 'req-y) new-y)
  (when (/= new-y (widget-y w))
    (queue-set-geometry w)))

(defmethod set-cursor ((w widget) cursor foreground background)
  (set-widget-cursor w cursor foreground background))

(defmethod get-background ((w widget))
  (widget-background w))

(defmethod set-background ((w widget) background)
  (setf (widget-background w) background)
  (queue-redraw w))

(defmethod show ((w widget))
  (xlib:map-subwindows (widget-xwin w))
  (xlib:map-window (widget-xwin w)))

(defmethod hide ((w widget))
  (xlib:unmap-subwindows (widget-xwin w))
  (xlib:unmap-window (widget-xwin w)))

(defmethod focus ((w widget))
  (when (widget-mapped w)
    (xlib:set-input-focus (context-dpy *context*) (widget-xwin w) :parent)))

(defmethod destroy ((w widget))
  (queue-destroy w))

(defmethod %destroy ((w widget))
  (xlib:unmap-subwindows (widget-xwin w))
  (xlib:unmap-window (widget-xwin w))
  (xlib:display-finish-output (context-dpy *context*))
  (xlib:destroy-window (widget-xwin w)))

;; Binding listeners and emitting signals
(defmethod bind ((w widget) signal fun &optional cb-data)
  (let ((ref (gensym "BIND")))
    (push (list ref fun cb-data) (gethash signal (listeners w)))
    ref))

(defmethod unbind ((w widget) ref)
  (maphash #'(lambda (k v)
               (declare (ignore k))
               (remove-if #'(lambda (b) (eq (car b) ref)) v))
           (listeners w)))

(defmethod emit ((w widget) signal params)
  (loop for (ref fun cb-data) in (gethash signal (listeners w)) do
    (funcall fun w signal params cb-data)))

;; These are here to provide a fallback implementation,
;; but widgets will want to specialize on them.
(defmethod on-relocate ((w widget) x y)
  (emit w :relocate (list x y)))

(defmethod on-resize ((w widget) width height)
  (emit w :resize (list width height)))

(defmethod draw ((w widget))
  (emit w :draw nil))

;; These will probably not need to be specialized for widget classes:
(defmethod on-configure-notify ((w widget) params)
  (let ((current-x (widget-x w))
        (current-y (widget-y w))
        (current-width (widget-width w))
        (current-height (widget-height w)))
    (destructuring-bind (x y width height) params
      ;; First, unconditionally update the widget slots:
      (setf (widget-x w) x
            (widget-y w) y
            (widget-width w) width
            (widget-height w) height)
      ;; Then, invoke the relocate handler if the location really changed:
      (when (or (/= x current-x) (/= y current-y))
        (on-relocate w x y))
      ;; Then, invoke the resize handler if the size really changed:
      (when (or (/= width current-width) (/= height current-height))
        (on-resize w width height))))
  ;; Finally, emit as signal for listeners (if any):
  (emit w :configure-notify params))

(defmethod on-destroy-notify ((w widget) params)
  (emit w :destroy-notify params)
  (let ((xwid (xlib:window-id (widget-xwin w))))
    (remhash xwid *widget-table*))
  (setf (widget-xwin w) nil))

(defmethod on-map-notify ((w widget) params)
  (setf (widget-mapped w) t)
  (emit w :map-notify params))

(defmethod on-unmap-notify ((w widget) params)
  (setf (widget-mapped w) nil)
  (emit w :unmap-notify params))

(defmethod on-exposure ((w widget) params)
  (queue-redraw w)
  (emit w :exposure params))

;; On a generic widget, most events are just re-emitted as signals.
;; Various widgets will specialize these according to their workings.
(defmethod on-client-message ((w widget) params)
  (emit w :client-message params))

(defmethod on-enter-notify ((w widget) params)
  (emit w :enter-notify params))

(defmethod on-leave-notify ((w widget) params)
  (emit w :leave-notify params))

(defmethod on-focus-in ((w widget) params)
  (emit w :focus-in params))

(defmethod on-focus-out ((w widget) params)
  (emit w :focus-out params))

(defmethod on-button-press ((w widget) params)
  (emit w :button-press params))

(defmethod on-button-release ((w widget) params)
  (emit w :button-release params))

(defmethod on-key-press ((w widget) params)
  (emit w :key-press params))

(defmethod on-key-release ((w widget) params)
  (emit w :key-release params))
