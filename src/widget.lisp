(in-package #:barium)

(defvar *widget-table* (make-hash-table :test 'equal))
(defvar *user-dispatch-table* (make-hash-table :test 'equal))

(defclass widget ()
  ((xwin :initarg :xwin :initform nil :accessor widget-xwin)))

(defmethod print-object ((w widget) stream)
  (print-unreadable-object (w stream :type t)
    (with-slots (xwin) w
      (format stream "XWIN=~A" xwin))))

(defmethod show ((w widget))
  (xlib:map-window (widget-xwin w)))

(defmethod hide ((w widget))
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

(defmethod bind ((w widget) event-type fun)
  (format t "bind: ~A ~A~%" (window-id (widget-xwin w)) event-type)
  (let ((key (list (window-id (widget-xwin w)) event-type)))
    (setf (gethash key *user-dispatch-table*) fun)))

(defmethod dispatch-user-cb ((w widget) event-type params)
  (let* ((key (list (window-id (widget-xwin w)) event-type))
         (fun (gethash key *user-dispatch-table*)))
    (when fun
      (funcall fun w event-type params))))

;; On a generic widget, events are just dispatched to user callbacks (if any):
(defmethod on-configure-notify ((w widget) params)
  (dispatch-user-cb w :configure-notify params))

(defmethod on-exposure ((w widget) params)
  (dispatch-user-cb w :exposure params))

(defmethod on-button-press ((w widget) params)
  (dispatch-user-cb w :button-press params))

(defmethod on-button-release ((w widget) params)
  (dispatch-user-cb w :button-release params))

(defmethod on-key-press ((w widget) params)
  (dispatch-user-cb w :key-press params))

(defmethod on-key-release ((w widget) params)
  (dispatch-user-cb w :key-release params))
