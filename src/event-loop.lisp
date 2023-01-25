(in-package #:barium)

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

(defun get-widget (xwin)
  (gethash (window-id xwin) *widget-table*))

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
      (draw w))
    (setf *redraw-list* nil)))

(defun process-events (&key timeout)
  (xlib:event-case ((context-dpy *context*)
                    :force-output-p t :discard-p t
                    :timeout timeout)
    (:configure-notify
     (event-window x y width height)
     (on-configure-notify (get-widget event-window) (list x y width height))
     nil)
    (:exposure
     (event-window x y width height count)
     (do-redraw)
     (on-exposure (get-widget event-window) (list x y width height count))
     nil)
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
     t)))

(defun event-loop (&key timeout)
  (setf *exit-event-loop* nil)
  (loop
    (if *exit-event-loop*
        (return-from event-loop))
    ;;(format t "event-loop~%")

    ;; Process inbound X events
    (process-events :timeout timeout)

    ;; Perform pending grid operations
    (do-grid-layout)
    (do-grid-resize)

    ;; Set geometry on queued widgets
    (do-set-geometry)

    ;; Redraw widgets queued for redrawing
    (do-redraw)))
