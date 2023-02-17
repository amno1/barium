(in-package #:barium)

(defparameter *report-interval* 10)
(defparameter *frames-per-second* 30)

(defparameter *report-period*
  (* *report-interval* internal-time-units-per-second))
(defparameter *frame-period*
  (/ internal-time-units-per-second *frames-per-second*))

(defvar *last-t* nil)
(defvar *last-frame* nil)
(defvar *frame-count* 0)
(defvar *loop-count* 0)

(defvar *idle-funs* nil)

(defun report-rate ()
  (when *report-interval*
    (incf *loop-count*)
    (loop while (>= (- (get-internal-real-time) *last-t*) *report-period*) do
      (let* ((fps (/ *loop-count* *report-interval*))
             (draw-fps (/ *frame-count* *report-interval*)))
        (format *terminal-io*
                "~A widgets; ~D iters; ~D redraws in ~3,2F s = ~4,1F/s (~4,1F FPS)~%"
                (hash-table-count *widget-table*)
                *loop-count* *frame-count* *report-interval* fps draw-fps))
      (incf *last-t* *report-period*)
      (setf *loop-count* 0
            *frame-count* 0))))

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

(defun do-idle-funs ()
  (when *idle-funs*
    (dolist (fn *idle-funs*)
      (funcall fn))))

(defun do-redraw ()
  (when *redraw-list*
    (dolist (w *redraw-list*)
      (when (widget-mapped w)
        (handler-case (draw w)
          (xlib:request-error (c)
            (format t "Caught ~A~%" c)))))
    (setf *redraw-list* nil)))

(defun do-frame ()
  (loop while (>= (- (get-internal-real-time) *last-frame*) *frame-period*) do
    (incf *frame-count*)
    (incf *last-frame* *frame-period*)

    ;; Set geometry on queued widgets
    (do-set-geometry)

    ;; Run updates and redraw queued widgets
    (do-idle-funs)
    (do-redraw)))

(defun do-destroy ()
  (when *destroy-list*
    (dolist (w *destroy-list*)
      (handler-case (%destroy w)
        (xlib:window-error (c)
          (format t "Caught ~A~%" c))))
    (setf *destroy-list* nil)))

(defun get-widget (xwin)
  (gethash (xlib:window-id xwin) *widget-table*))

;; Wait for and process events from X,
;; but do not wait longer than until next redraw
(defun process-events (dpy)
  (let* ((start-time (get-internal-real-time))
         (timeout (/ (- (+ *last-frame*  *frame-period*) start-time)
                     internal-time-units-per-second)))
    (xlib:event-case (dpy
                      :force-output-p t :discard-p t
                      :timeout (max 0.001 timeout))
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
       t)
      (:exposure
       (event-window x y width height count)
       (on-exposure (get-widget event-window) (list x y width height count))
       t)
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

(defun event-loop ()
  (let ((dpy (context-dpy *context*))
        (*exit-event-loop* nil))

    (let ((time (get-internal-real-time)))
      (setf *last-t* time
            *last-frame* time))

    (loop while (not *exit-event-loop*) do

      (report-rate)

      ;; Perform pending grid operations
      (do-grid-layout)
      (do-grid-resize)

      (do-frame)

      ;; Destroy queued widgets
      (do-destroy)

      ;; This is most ugly, but we mix Xlib and XCB (the former due to Xft)
      ;; and this is the only way I found to make it work ...
      (xlib::xflush (xlib:display-ptr-xlib dpy))

      (process-events dpy))

    ;; Destroy all top-level windows
    (loop for w being the hash-values of *widget-table* do
      (when (eq (class-name (class-of w)) 'ba:top-window)
        (%destroy w)))

    ;; Final round of processing events
    (process-events dpy)))
