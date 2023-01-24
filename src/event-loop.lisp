(in-package #:barium)

(defvar *exit-event-loop*)

(defun exit-loop ()
  (setf *exit-event-loop* t))

(defvar *set-geometry-list* nil)

(defun queue-set-geometry (widget)
  (setf *set-geometry-list* (nunion (list widget) *set-geometry-list*)))

(defvar *redraw-list* nil)

(defun queue-redraw (widget)
  (setf *redraw-list* (nunion (list widget) *redraw-list*)))

(defun dispatch (fun xwin params)
  (let ((widget (gethash (window-id xwin) *widget-table*)))
    (when widget
      (funcall fun widget params))))

(defun do-set-geometry ()
  (when *set-geometry-list*
    (dolist (w *set-geometry-list*)
      (set-geometry w))
    (setf *set-geometry-list* nil)))

(defun do-redraw ()
  (when *redraw-list*
    (dolist (w *redraw-list*)
      (draw w))
    (setf *redraw-list* nil)))

(defun process-events (&key timeout)
  (xlib:event-case ((context-dpy *context*)
                    :force-output-p t :discard-p t
                    :timeout timeout)
    (:configure-notify
     (event-window x y width height)
     (dispatch 'on-configure-notify event-window (list x y width height))
     nil)
    (:exposure
     (event-window x y width height count)
     (do-redraw)
     (dispatch 'on-exposure event-window (list x y width height count))
     nil)
    (:map-notify
     (event-window override-redirect-p)
     (dispatch 'on-map-notify event-window (list override-redirect-p))
     t)
    (:unmap-notify
     (event-window override-redirect-p)
     (dispatch 'on-unmap-notify event-window (list override-redirect-p))
     t)
    (:enter-notify
     (event-window mode state x y)
     (dispatch 'on-enter-notify event-window (list mode state x y))
     t)
    (:leave-notify
     (event-window mode state x y)
     (dispatch 'on-leave-notify event-window (list mode state x y))
     t)
    (:focus-in
     (event-window kind mode state x y)
     (dispatch 'on-focus-in event-window (list kind mode state x y))
     t)
    (:focus-out
     (event-window kind mode state x y)
     (dispatch 'on-focus-out event-window (list kind mode state x y))
     t)
    (:button-press
     (event-window state code x y)
     (dispatch 'on-button-press event-window (list state code x y))
     t)
    (:button-release
     (event-window state code x y)
     (dispatch 'on-button-release event-window (list state code x y))
     t)
    (:key-press
     (event-window state code x y)
     (dispatch 'on-key-press event-window (list state code x y))
     t)
    (:key-release
     (event-window state code x y)
     (dispatch 'on-key-release event-window (list state code x y))
     t)))

(defun event-loop (&key timeout)
  (setf *exit-event-loop* nil)
  (loop
    (if *exit-event-loop*
        (return-from event-loop))
    ;;(format t "event-loop~%")

    ;; Process inbound X events
    (process-events :timeout timeout)

    ;; Set geometry on queued widgets
    (do-set-geometry)

    ;; Redraw widgets queued for redrawing
    (do-redraw)))
