;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defparameter *report-interval* 10)
(defparameter *frames-per-second* 60)

(defparameter *report-period*
  (* *report-interval* internal-time-units-per-second))
(defparameter *frame-period*
  (/ internal-time-units-per-second *frames-per-second*))

(defvar *last-t* nil)
(defvar *last-frame* nil)
(defvar *frame-count* 0)
(defvar *loop-count* 0)

(defun report-rate ()
  (when *report-interval*
    (incf *loop-count*)
    (loop while (>= (- (get-internal-real-time) *last-t*) *report-period*) do
      (let* ((fps (/ *loop-count* *report-interval*))
             (draw-fps (/ *frame-count* *report-interval*)))
        (format *terminal-io*
                "~&~:D widgets; ~:D cached TEs; ~:D iters; ~:D redraws in ~3,2F s = ~4,1F/s (~4,1F FPS)~%"
                (hash-table-count *widget-table*)
                (hash-table-count *text-extents-cache*)
                *loop-count* *frame-count* *report-interval* fps draw-fps))
      (incf *last-t* *report-period*)
      (setf *loop-count* 0
            *frame-count* 0))))

(defvar *exit-event-loop*)

(defun exit-loop ()
  (setf *exit-event-loop* t))

(defvar *grid-layout-list* nil)

(defun queue-grid-layout (grid)
  (unless (member grid *grid-layout-list*)
    (push grid *grid-layout-list*)))

(defvar *grid-resize-list* nil)

(defun queue-grid-resize (grid)
  (unless (member grid *grid-resize-list*)
    (push grid *grid-resize-list*)))

(defvar *set-geometry-list* nil)
(defvar *set-position-list* nil)
(defvar *set-size-list* nil)

(defun queue-set-geometry (widget)
  (unless (member widget *set-geometry-list*)
    (push widget *set-geometry-list*)))

(defun queue-set-position (widget)
  (unless (member widget *set-position-list*)
    (push widget *set-position-list*)))

(defun queue-set-size (widget)
  (unless (member widget *set-size-list*)
    (push widget *set-size-list*)))

(defvar *refresh-list* nil)

(defun enable-refresh (widget)
  (setf *refresh-list* (nunion (list widget) *refresh-list*)))
(defun disable-refresh (widget)
  (setf *refresh-list* (delete widget *refresh-list*)))

(defvar *redraw-list* nil)

(defun queue-redraw (widget)
  (unless (member widget *redraw-list*)
    (push widget *redraw-list*)))

(defvar *destroy-list* nil)

(defun queue-destroy (widget)
  (unless (member widget *destroy-list*)
    (push widget *destroy-list*)))

(defun unqueue-widget (widget)
  (setf *grid-layout-list* (delete widget *grid-layout-list*)
        *grid-resize-list* (delete widget *grid-resize-list*)
        *set-geometry-list* (delete widget *set-geometry-list*)
        *redraw-list* (delete widget *redraw-list*)
        *destroy-list* (delete widget *destroy-list*)))

(defun do-grid-layout ()
  (loop while *grid-layout-list* do
    (layout (pop *grid-layout-list*))))

(defun do-grid-resize ()
  (loop while *grid-resize-list* do
    (let ((g (pop *grid-resize-list*)))
      (on-event g (make-resize-event :width (widget-width (grid-owner g))
                                     :height (widget-height (grid-owner g)))))))

(defun do-set-geometry ()
  (loop while *set-geometry-list* do
    (set-geometry (pop *set-geometry-list*)))
  (loop while *set-position-list* do
    (set-position (pop *set-position-list*)))
  (loop while *set-size-list* do
    (set-size (pop *set-size-list*))))

(defun do-refresh ()
  (dolist (w *refresh-list*)
    (refresh w)))

(defun do-redraw ()
  (loop while *redraw-list* do
    (draw (pop *redraw-list*))))

(defun do-frame ()
  (let ((now (get-internal-real-time)))
    (when (<= *last-frame* (- now (* 2 *frame-period*)))
      (setf *last-frame* (- now *frame-period*)))
    (when (<= *last-frame* (- now *frame-period*))
      (incf *frame-count*)
      (incf *last-frame* *frame-period*)

      ;; Run frame refresh handlers and redraw queued widgets
      (do-refresh)
      (do-redraw))))

(defun do-destroy ()
  (loop while *destroy-list* do
    (destroy (pop *destroy-list*))))

(defun containing-widget (c wp w)
  "Return w if c is (direct or indirect) parent of w; c otherwise."
  (cond
    ((eq (class-name (class-of wp)) 'root-window)
     c)
    ((eq c wp)
      w)
    (t
     (containing-widget c (widget-parent wp) w))))

(defun grab-redirect (w)
  "Return w if it is equal to, or contained by, the current top of grab-stack;
also return w if the grab-stack is empty. Otherwise return the current top of
grab-stack."
  (when w
    (let ((gw (car (context-grabstack *context*))))
      (if (null gw)
          w
          (containing-widget gw w w)))))

(defun get-widget (xwin)
  (gethash xwin *widget-table*))

(defun get-widget* (xwin)
  (grab-redirect (get-widget xwin)))

(defmacro with-widget ((win w) &body body)
  `(let ((,w (get-widget ,win)))
     (when ,w
       ,@body)))

(defmacro with-widget* ((win w) &body body)
  `(let ((,w (get-widget* ,win)))
     (when ,w
       ,@body)))

(defun update-last-event-time (time)
  (with-slots (last-event-time) *context*
    (setf last-event-time (max time last-event-time))))

;; Wait for and process events from X,
;; but do not wait longer than until next redraw
(defun process-events (dpy)
  (let* ((now (get-internal-real-time))
         (timeout (/ (+ *last-frame*  *frame-period* (- now))
                     internal-time-units-per-second)))
    (xlib:event-case (dpy (max 0.001 timeout) evt)
      (:client-message (win message-type format data)
       (let ((wm-protos (xlib:intern-atom dpy "WM_PROTOCOLS" t))
             (wm-del-win (xlib:intern-atom dpy "WM_DELETE_WINDOW" t))
             (wm-take-focus (xlib:intern-atom dpy "WM_TAKE_FOCUS" t)))
         (with-widget (win w)
           (let ((proto-evt (xlib:client-message-get-protocol-event data)))
             (cond
               ((and (eql message-type wm-protos) (eql proto-evt wm-del-win))
                (close-window w))
               ((and (eql message-type wm-protos) (eql proto-evt wm-take-focus))
                (let ((time (xlib:client-message-get-timestamp data)))
                  (update-last-event-time time)
                  (focus w)))
               (t
                (on-event w (make-client-message-event
                             :msgtype message-type
                             :format format
                             :data data))))))))
      (:configure-notify (win x y width height send-event)
       (with-widget (win w)
         (if (and (eq (class-name (class-of w)) 'window) (null send-event))
             ;; Top-level window, direct from X - since window is reparented,
             ;; we cannot use the position.
             (on-event (get-widget win)
                       (make-configure-notify-event
                        :x (widget-x w) :y (widget-y w)
                        :width width :height height))
             ;; Sub-window widget or sent by WM - all fields valid
             (on-event (get-widget win)
                       (make-configure-notify-event
                        :x x :y y :width width :height height)))))
      (:expose (win x y width height count)
       (with-widget (win w)
         (on-event w (make-exposure-event
                      :x x :y y :width width :height height :count count))))
      (:destroy-notify (win)
       (with-widget (win w) (on-event w (make-destroy-notify-event))))
      (:map-notify (win override-redirect)
       (with-widget (win w)
         (on-event
          w (make-map-notify-event :override-redirect override-redirect))))
      (:unmap-notify (win)
       (with-widget (win w) (on-event w (make-unmap-notify-event))))
      (:enter-notify (time win mode state x y)
       (update-last-event-time time)
       (with-widget (win w)
         (on-event
          w (make-enter-notify-event :mode mode :state state :x x :y y))))
      (:leave-notify (time win mode state x y)
       (update-last-event-time time)
       (with-widget (win w)
         (on-event
          w (make-leave-notify-event :mode mode :state state :x x :y y))))
      (:focus-in (win mode detail)
       (with-widget* (win w)
         (on-event w (make-focus-in-event :mode mode :detail detail))))
      (:focus-out (win mode detail)
       (with-widget* (win w)
         (on-event w (make-focus-out-event :mode mode :detail detail))))
      (:button-press (time win state button x y)
       (update-last-event-time time)
       (with-widget* (win w)
         (on-event
          w (make-button-press-event :state state :button button :x x :y y))))
      (:button-release (time win state button x y)
       (update-last-event-time time)
       (with-widget* (win w)
         (on-event
          w (make-button-release-event :state state :button button :x x :y y))))
      (:key-press (time win state keycode x y)
       (update-last-event-time time)
       (with-widget* (win w)
         (if (widget-xic w)
             (unless (xlib:filter-event evt win)
               (multiple-value-bind (text keysym)
                   (xlib:xmb-lookup-string (widget-xic w) evt)
                 (on-event w (make-key-press-event
                              :state state :keycode keycode :keysym keysym
                              :text text :x x :y y))))
             (multiple-value-bind (text keysym) (xlib:lookup-string evt)
               (on-event w (make-key-press-event
                            :state state :keycode keycode :keysym keysym
                            :text text :x x :y y))))))
      (:key-release (time win state keycode x y)
       (update-last-event-time time)
       (with-widget* (win w)
         (multiple-value-bind (text keysym) (xlib:lookup-string evt)
           (on-event w (make-key-release-event
                        :state state :keycode keycode :keysym keysym
                        :text text :x x :y y)))))
      (:motion-notify (time win state x y)
       (update-last-event-time time)
       (with-widget* (win w)
         (on-event
          w (make-motion-notify-event :state state :x x :y y)))))))

(defun event-loop ()
  (let ((dpy (context-dpy *context*))
        (*exit-event-loop* nil))

    (let ((time (get-internal-real-time)))
      (setf *last-t* time
            *last-frame* time))

    (loop while (not *exit-event-loop*) do

      (report-rate)

      ;; Perform pending grid & geometry operations
      (do-grid-layout)
      (do-grid-resize)
      (do-set-geometry)

      (do-frame)

      ;; Destroy queued widgets
      (do-destroy)

      (process-events dpy))

    ;; Destroy all top-level windows
    (loop for w being the hash-values of *widget-table* do
      (when (eq (class-name (class-of w)) 'window)
        (queue-destroy w)))

    ;; Final round of processing events
    (loop while (> (hash-table-count *widget-table*) 0) do
      (report-rate)
      (do-destroy)
      (process-events dpy))))
