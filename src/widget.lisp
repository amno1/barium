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
   &key parent x y width height (background #x333333)
     (event-flags '(:structure-notify :exposure)))
  (let ((xwid (xlib:create-window
               :parent (widget-xwin parent)
               :x x :y y :width width :height height
               :background background
               :event-mask (apply #'xlib:make-event-mask event-flags))))
    (setf (widget-xwin w) xwid
          (widget-parent w) parent
          (widget-x w) x
          (widget-y w) y
          (widget-width w) width
          (widget-height w) height
          (widget-background w) background
          (gethash (xlib:window-id xwid) *widget-table*) w)))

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
(defmethod resize ((w widget) width height)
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
          (resize w width height))))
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
