(in-package #:barium)

(defparameter *report-interval* 10)
(defvar *last-t* nil)
(defvar *loop-count* 0)

(defvar *idle-funs* nil)

(defun report-rate ()
  (when *report-interval*
    (incf *loop-count*)
    (let ((time (get-internal-real-time)))
      (unless *last-t*
        (setf *last-t* time))
      (when (>= (- time *last-t*)
                (* *report-interval* internal-time-units-per-second))
        (let* ((seconds (/ (- time *last-t*) internal-time-units-per-second))
               (fps (/ *loop-count* seconds)))
          (format *terminal-io*
                  "~A widgets; ~D iterations in ~3,2F seconds = ~5,2F/s~%"
                  (hash-table-count *widget-table*)
                  *loop-count* seconds fps))
        (setf *last-t* time)
        (setf *loop-count* 0)))))

(defvar *exit-event-loop*)

(defun exit-loop ()
  (setf *exit-event-loop* t))

(defvar *grid-layout-list* nil)

(defun queue-grid-layout (grid)
  (setf *grid-layout-list* (nunion (list grid) *grid-layout-list*)))

(defvar *grid-resize-list* nil)

(defun queue-grid-resize (grid)
  (setf *grid-resize-list* (nunion (list grid) *grid-resize-list*)))

(defvar *set-geometry-list* nil)

(defun queue-set-geometry (widget)
  (setf *set-geometry-list* (nunion (list widget) *set-geometry-list*)))

(defvar *redraw-list* nil)

(defun queue-redraw (widget)
  (setf *redraw-list* (nunion (list widget) *redraw-list*)))

(defvar *destroy-list* nil)

(defun queue-destroy (widget)
  (setf *destroy-list* (nunion (list widget) *destroy-list*)))

(defun do-grid-layout ()
  (when *grid-layout-list*
    (dolist (g *grid-layout-list*)
      (layout g))
    (setf *grid-layout-list* nil)))

(defun do-grid-resize ()
  (when *grid-resize-list*
    (dolist (g *grid-resize-list*)
      (on-resize g (widget-width (grid-owner g)) (widget-height (grid-owner g))))
    (setf *grid-resize-list* nil)))

(defun do-set-geometry ()
  (when *set-geometry-list*
    (dolist (w *set-geometry-list*)
      (set-geometry w))
    (setf *set-geometry-list* nil)))

(defun do-redraw ()
  (when *redraw-list*
    (dolist (w *redraw-list*)
      (when (widget-mapped w)
        (handler-case (draw w)
          (xlib:request-error (c)
            (format t "Caught ~A~%" c)))))
    (setf *redraw-list* nil)))

(defun do-destroy ()
  (when *destroy-list*
    (dolist (w *destroy-list*)
      (handler-case (%destroy w)
        (xlib:window-error (c)
          (format t "Caught ~A~%" c))))
    (setf *destroy-list* nil)))

(defun get-widget (xwin)
  (gethash (xlib:window-id xwin) *widget-table*))

(defun process-events (&key timeout)
  (let ((dpy (context-dpy *context*)))
    (xlib:event-case (dpy
                      :force-output-p t :discard-p t
                      :timeout timeout)
      (:client-message
       (event-window type format data)
       (if (and (eq type :WM_PROTOCOLS)
                (eq (xlib:atom-name dpy (aref data 0)) :WM_DELETE_WINDOW))
           (on-close (get-widget event-window))
           (on-client-message (get-widget event-window) (list type format data)))
       t)
      (:configure-notify
       (event-window x y width height)
       (on-configure-notify (get-widget event-window) (list x y width height))
       nil)
      (:exposure
       (event-window x y width height count)
       (do-redraw)
       (on-exposure (get-widget event-window) (list x y width height count))
       nil)
      (:destroy-notify
       (event-window)
       (on-destroy-notify (get-widget event-window) nil)
       t)
      (:map-notify
       (event-window override-redirect-p)
       (on-map-notify (get-widget event-window) (list override-redirect-p))
       t)
      (:unmap-notify
       (event-window override-redirect-p)
       (on-unmap-notify (get-widget event-window) (list override-redirect-p))
       t)
      (:enter-notify
       (event-window mode state x y)
       (on-enter-notify (get-widget event-window) (list mode state x y))
       t)
      (:leave-notify
       (event-window mode state x y)
       (on-leave-notify (get-widget event-window) (list mode state x y))
       t)
      (:focus-in
       (event-window kind mode state x y)
       (on-focus-in (get-widget event-window) (list kind mode state x y))
       t)
      (:focus-out
       (event-window kind mode state x y)
       (on-focus-out (get-widget event-window) (list kind mode state x y))
       t)
      (:button-press
       (event-window state code x y)
       (on-button-press (get-widget event-window) (list state code x y))
       t)
      (:button-release
       (event-window state code x y)
       (on-button-release (get-widget event-window) (list state code x y))
       t)
      (:key-press
       (event-window state code x y)
       (on-key-press (get-widget event-window) (list state code x y))
       t)
      (:key-release
       (event-window state code x y)
       (on-key-release (get-widget event-window) (list state code x y))
       t))))

(defun event-loop (&key timeout)
  (let ((*exit-event-loop* nil))
    (loop while (not *exit-event-loop*) do

      ;; Process inbound X events
      (process-events :timeout timeout)

      ;; Perform pending grid operations
      (do-grid-layout)
      (do-grid-resize)

      ;; Set geometry on queued widgets
      (do-set-geometry)

      ;; Redraw widgets queued for redrawing
      ;; FIXME scheduled to happen no more frequently than vsync
      (do-redraw)

      ;; Destroy queued widgets
      (do-destroy)

      ;; FIXME calls should be scheduled to happen with a
      ;; specified period (vsync).
      (when *idle-funs*
          (dolist (fn *idle-funs*)
            (funcall fn)))

      (report-rate))))
