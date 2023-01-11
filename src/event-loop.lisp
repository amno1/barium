(in-package #:barium)

(defvar *dispatch-table* (make-hash-table :test 'equal))

(defvar *exit-event-loop*)

(defun print-dispatch-table ()
  (loop
    for k being the hash-keys in *dispatch-table* using (hash-value v)
    do (format t "~&~A -> ~A~%" k v)))

(defun bind (widget event-type fun)
  (format t "bind: ~A ~A~%" (window-id (widget-xwin widget)) event-type)
  (let ((key (list (window-id (widget-xwin widget)) event-type)))
    (setf (gethash key *dispatch-table*) (list fun widget))))

(defun exit-loop ()
  (setf *exit-event-loop* t))

(defun dispatch (xwid event-type params)
  (let ((slot (gethash (list xwid event-type) *dispatch-table*)))
    (when slot
      (funcall (first slot) (second slot) event-type params))))

(defun process-events (&key timeout)
  (xlib:event-case ((context-dpy *context*)
                    :force-output-p t :discard-p t
                    :timeout timeout)
    (:configure-notify
     (event-window x y width height)
     (dispatch (window-id event-window)
               :configure-notify (list x y width height))
     t)
    (:exposure
     (event-window x y width height count)
     (dispatch (window-id event-window)
               :exposure (list x y width height count))
     t)
    (:button-press
     (event-window state code x y)
     (dispatch (window-id event-window)
               :button-press (list state code x y))
     t)
    (:button-release
     (event-window state code x y)
     (dispatch (window-id event-window)
               :button-release (list state code x y))
     t)
    (:key-press
     (event-window state code x y)
     (dispatch (window-id event-window)
               :key-press (list state code x y))
     t)
    (:key-release
     (event-window state code x y)
     (dispatch (window-id event-window)
               :key-release (list state code x y))
     t)))

(defun event-loop (&key timeout)
  (setf *exit-event-loop* nil)
  (loop
    (if *exit-event-loop*
        (return-from event-loop))
    (format t "event-loop~%")
    (process-events :timeout timeout)))
