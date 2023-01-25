(in-package #:barium)

;; FIXME should be part of *context* and initialized as part of context init
(defvar *widget-table* (make-hash-table))

(defclass widget ()
  ((xwin :initarg :xwin :accessor widget-xwin)
   (parent :initarg :parent :accessor widget-parent)
   (x :initarg :x :accessor widget-x)
   (y :initarg :y :accessor widget-y)
   (req-x :initform nil :accessor req-x)
   (req-y :initform nil :accessor req-y)
   (width :initarg :width :accessor widget-width)
   (height :initarg :height :accessor widget-height)
   (base-width :initform nil :accessor base-width)
   (base-height :initform nil :accessor base-height)
   (req-width :initform nil :accessor req-width)
   (req-height :initform nil :accessor req-height)
   (background :initarg :background :accessor widget-background)
   (listeners :initform (make-hash-table :test 'eq) :accessor listeners)))

(defmethod print-slots ((w widget) stream)
  (with-slots (xwin parent x y width height background) w
    (format stream "XWIN=~A PARENT=~A ~Ax~A at ~Ax~A BACKGROUND=~A"
            xwin parent width height x y background)))

(defmethod print-object ((w widget) stream)
  (print-unreadable-object (w stream :type t :identity t)
    (print-slots w stream)))

(defmethod initialize-instance :after
  ((w widget)
   &key parent
     (x 0) (y 0) req-x req-y
     width height base-width base-height req-width req-height
     background
     (event-flags '(:structure-notify :exposure)))
  (let* ((real-background (or background #xd9d9d9))
         (xwid (xlib:create-window
                :parent (widget-xwin parent)
                :x x :y y
                :width (or width base-width)
                :height (or height base-height)
                :background real-background
                :event-mask (apply #'xlib:make-event-mask event-flags))))
    (setf (widget-xwin w) xwid
          (widget-parent w) parent
          (widget-x w) x
          (widget-y w) y
          (req-x w) (or req-x x)
          (req-y w) (or req-y y)
          (widget-width w) (or width base-width)
          (widget-height w) (or height base-height)
          (base-width w) (or base-width width)
          (base-height w) (or base-height height)
          (req-width w) req-width
          (req-height w) req-height
          (widget-background w) real-background
          (gethash (xlib:window-id xwid) *widget-table*) w)))

;; User code calls these for managing a fixed layout, or top-level window
(defmethod move ((w widget) x y)
  ;; anchor current width and height
  (setf (slot-value w 'req-width) (xlib:drawable-width (widget-xwin w))
        (slot-value w 'req-height) (xlib:drawable-height (widget-xwin w)))
  ;; set new origin
  (set-x w x)
  (set-y w y))

(defmethod resize ((w widget) width height)
  (set-width w width)
  (set-height w height))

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
  (when (/= (xlib:drawable-x (widget-xwin w)) (req-x w))
    (setf (xlib:drawable-x (widget-xwin w)) (max 0 (req-x w))))
  (when (/= (xlib:drawable-y (widget-xwin w)) (req-y w))
    (setf (xlib:drawable-y (widget-xwin w)) (max 0 (req-y w))))
  (when (/= (xlib:drawable-width (widget-xwin w)) (target-width w))
    (setf (xlib:drawable-width (widget-xwin w)) (max 1 (target-width w))))
  (when (/= (xlib:drawable-height (widget-xwin w)) (target-height w))
    (setf (xlib:drawable-height (widget-xwin w)) (max 1 (target-height w)))))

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

(defmethod show ((w widget))
  (xlib:map-subwindows (widget-xwin w))
  (xlib:map-window (widget-xwin w)))

(defmethod hide ((w widget))
  (xlib:unmap-subwindows (widget-xwin w))
  (xlib:unmap-window (widget-xwin w)))

(defmethod destroy ((w widget))
  (let ((xwid (window-id (widget-xwin w))))
    (remhash xwid *widget-table*))
  (xlib:destroy-window (widget-xwin w))
  (setf (widget-xwin w) nil))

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
  'no-op)

(defmethod on-resize ((w widget) width height)
  'no-op)

(defmethod draw ((w widget))
  'no-op)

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
      (if (or (/= x current-x) (/= y current-y))
          (on-relocate w x y))
      ;; Then, invoke the resize handler if the size really changed:
      (if (or (/= width current-width) (/= height current-height))
          (on-resize w width height))))
  ;; Finally, emit as signal for listeners (if any):
  (emit w :configure-notify params))

(defmethod on-map-notify ((w widget) params)
  (emit w :map-notify params))

(defmethod on-unmap-notify ((w widget) params)
  (emit w :unmap-notify params))

(defmethod on-exposure ((w widget) params)
  (queue-redraw w)
  (emit w :exposure params))

;; On a generic widget, most events are just re-emitted as signals.
;; Various widgets will specialize these according to their workings.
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
