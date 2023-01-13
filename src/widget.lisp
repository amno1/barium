(in-package #:barium)

(defvar *widget-table* (make-hash-table :test 'equal))
(defvar *user-dispatch-table* (make-hash-table :test 'equal))

(defclass widget ()
  ((xwin :initarg :xwin :initform nil :accessor widget-xwin)
   (x :initarg :x :initform nil :accessor widget-x)
   (y :initarg :y :initform nil :accessor widget-y)
   (width :initarg :width :initform nil :accessor widget-width)
   (height :initarg :height :initform nil :accessor widget-height)))

(defmethod print-object ((w widget) stream)
  (print-unreadable-object (w stream :type t)
    (with-slots (xwin x y width height) w
      (format stream "XWIN=~A ~Ax~A at ~Ax~A" xwin width height x y))))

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

;; Generate a synthetic expose event
(defmethod expose ((w widget))
  (on-exposure w (list 0 0 (widget-width w) (widget-height w) 0)))

;; On a generic widget, events are just dispatched to user callbacks (if any):
(defmethod on-configure-notify ((w widget) params)
  (dispatch-user-cb w :configure-notify params))

(defmethod on-exposure ((w widget) params)
  (dispatch-user-cb w :exposure params))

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
