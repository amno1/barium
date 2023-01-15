(in-package #:barium)

(defvar *widget-table* (make-hash-table :test 'equal))
(defvar *user-dispatch-table* (make-hash-table :test 'equal))

(defclass widget ()
  ((xwin :initarg :xwin :accessor widget-xwin)
   (parent :initarg :parent :accessor widget-parent)
   (x :initarg :x :accessor widget-x)
   (y :initarg :y :accessor widget-y)
   (width :initarg :width :accessor widget-width)
   (height :initarg :height :accessor widget-height)
   (base-width :accessor base-width)
   (base-height :accessor base-height)
   (req-width :initform nil :accessor req-width)
   (req-height :initform nil :accessor req-height)
   (background :initarg :background :accessor widget-background)))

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
     (x 0) (y 0) width height base-width base-height req-width req-height
     (background #x333333)
     (event-flags '(:structure-notify :exposure)))
  (let ((xwid (xlib:create-window
               :parent (widget-xwin parent)
               :x x :y y
               :width (or width base-width)
               :height (or height base-height)
               :background background
               :event-mask (apply #'xlib:make-event-mask event-flags))))
    (setf (widget-xwin w) xwid
          (widget-parent w) parent
          (widget-x w) x
          (widget-y w) y
          (widget-width w) (or width base-width)
          (widget-height w) (or height base-height)
          (base-width w) (or base-width width)
          (base-height w) (or base-height height)
          (req-width w) req-width
          (req-height w) req-height
          (widget-background w) background
          (gethash (xlib:window-id xwid) *widget-table*) w)))

;; User code calls these for managing a fixed layout
(defmethod set-x ((w widget) x)
  (%set-x w x))

(defmethod set-y ((w widget) y)
  (%set-y w y))

(defmethod set-width ((w widget) width)
  (setf (req-width w) width))

(defmethod set-height ((w widget) height)
  (setf (req-height w) height))

;; N.B.: These setters are *not* setf-methods because they must not
;; run on inbound changes from X (e.g., from on-configure-notify),
;; only changes initiated by us.
(defun %set-x (w x)
  (when (/= (slot-value w 'x) x)
    (setf (slot-value w 'x) x)
    (queue-set-geometry w)))

(defun %set-y (w y)
  (when (/= (slot-value w 'y) y)
    (setf (slot-value w 'y) y)
    (queue-set-geometry w)))

(defun %set-width (w width)
  (when (/= (slot-value w 'width) width)
    (setf (slot-value w 'width) width)
    (queue-set-geometry w)))

(defun %set-height (w height)
  (when (/= (slot-value w 'height) height)
    (setf (slot-value w 'height) height)
    (queue-set-geometry w)))

;; Perform geometry change (triggered from event loop on queued requests)
(defmethod set-geometry ((w widget))
  (when (/= (xlib:drawable-x (widget-xwin w)) (widget-x w))
    (setf (xlib:drawable-x (widget-xwin w)) (widget-x w)))
  (when (/= (xlib:drawable-y (widget-xwin w)) (widget-y w))
    (setf (xlib:drawable-y (widget-xwin w)) (widget-y w)))
  (when (/= (xlib:drawable-width (widget-xwin w)) (widget-width w))
    (setf (xlib:drawable-width (widget-xwin w)) (widget-width w)))
  (when (/= (xlib:drawable-height (widget-xwin w)) (widget-height w))
    (setf (xlib:drawable-height (widget-xwin w)) (widget-height w))))

(defmethod target-width ((w widget))
  (or (req-width w) (base-width w)))

(defmethod target-height ((w widget))
  (or (req-height w) (base-height w)))

;; These will hook into the grid, triggering recomputation
(defmethod (setf base-width) (new-width (w widget))
  (setf (slot-value w 'base-width) new-width)
  ;; This will be conditional on the widget *not* being placed into a grid.
  ;; I.e., this is what we do in a fixed layout:
  (let ((tgt-width (target-width w)))
    (when (/= tgt-width (widget-width w))
      (%set-width w tgt-width))))

(defmethod (setf base-height) (new-height (w widget))
  (setf (slot-value w 'base-height) new-height)
  ;; This will be conditional on the widget *not* being placed into a grid.
  ;; I.e., this is what we do in a fixed layout:
  (let ((tgt-height (target-height w)))
    (when (/= tgt-height (widget-height w))
      (%set-height w tgt-height))))

(defmethod (setf req-width) (new-width (w widget))
  (setf (slot-value w 'req-width) new-width)
  ;; This will be conditional on the widget *not* being placed into a grid.
  ;; I.e., this is what we do in a fixed layout:
  (let ((tgt-width (target-width w)))
    (when (/= tgt-width (widget-width w))
      (%set-width w tgt-width))))

(defmethod (setf req-height) (new-height (w widget))
  (setf (slot-value w 'req-height) new-height)
  ;; This will be conditional on the widget *not* being placed into a grid.
  ;; I.e., this is what we do in a fixed layout:
  (let ((tgt-height (target-height w)))
    (when (/= tgt-height (widget-height w))
      (%set-height w tgt-height))))

(defmethod show ((w widget))
  (xlib:map-subwindows (widget-xwin w))
  (xlib:map-window (widget-xwin w)))

(defmethod hide ((w widget))
  (xlib:unmap-subwindows (widget-xwin w))
  (xlib:unmap-window (widget-xwin w)))

(defmethod destroy ((w widget))
  (let ((xwid (window-id (widget-xwin w))))
    (maphash #'(lambda (k v)
                 (when (= (first k) xwid)
                   (remhash k *user-dispatch-table*)))
             *user-dispatch-table*)
    (remhash xwid *widget-table*))
  (xlib:destroy-window (widget-xwin w))
  (setf (widget-xwin w) nil))

;; Binding and dispatching user callbacks
(defmethod bind ((w widget) event-type fun)
  (format t "bind: ~A ~A~%" (window-id (widget-xwin w)) event-type)
  (let ((key (list (window-id (widget-xwin w)) event-type)))
    (setf (gethash key *user-dispatch-table*) fun)))

(defmethod dispatch-user-cb ((w widget) event-type params)
  (let* ((key (list (window-id (widget-xwin w)) event-type))
         (fun (gethash key *user-dispatch-table*)))
    (when fun
      (funcall fun w event-type params))))

;; These are here to provide a fallback implementation,
;; but widgets will want to specialize on them.
(defmethod on-resize ((w widget) width height)
  'no-op)

(defmethod draw ((w widget))
  'no-op)

;; These will probably not need to be specialized for widget classes:
(defmethod on-configure-notify ((w widget) params)
  (let ((current-width (widget-width w))
        (current-height (widget-height w)))
    (destructuring-bind (x y width height) params
      ;; First, update the widget slots:
      (setf (widget-x w) x
            (widget-y w) y
            (widget-width w) width
            (widget-height w) height)
      ;; Then, invoke the resize handler if the size really changed:
      (if (or (/= width current-width) (/= height current-height))
          (on-resize w width height))))
  ;; Finally, invoke registered user callback (if any):
  (dispatch-user-cb w :configure-notify params))

(defmethod on-exposure ((w widget) params)
  (queue-redraw w)
  (dispatch-user-cb w :exposure params))

;; On a generic widget, most events are just dispatched to user callbacks.
;; Various widgets will specialize these according to their workings.
(defmethod on-enter-notify ((w widget) params)
  (dispatch-user-cb w :enter-notify params))

(defmethod on-leave-notify ((w widget) params)
  (dispatch-user-cb w :leave-notify params))

(defmethod on-focus-in ((w widget) params)
  (dispatch-user-cb w :focus-in params))

(defmethod on-focus-out ((w widget) params)
  (dispatch-user-cb w :focus-out params))

(defmethod on-button-press ((w widget) params)
  (dispatch-user-cb w :button-press params))

(defmethod on-button-release ((w widget) params)
  (dispatch-user-cb w :button-release params))

(defmethod on-key-press ((w widget) params)
  (dispatch-user-cb w :key-press params))

(defmethod on-key-release ((w widget) params)
  (dispatch-user-cb w :key-release params))
