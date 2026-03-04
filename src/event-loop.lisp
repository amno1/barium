;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;;; Generic poll-based event loop with fd, timer and idle sources

(defclass fd-source ()
  ((fd :initarg :fd :accessor fd)
   (events :initform '(:in) :initarg :events)))

(defmethod get-fd-event ((fd-src fd-source))
  (with-slots (fd events) fd-src
    (cons fd events)))

(defmethod handle-input ((fd-src fd-source))
  "Handle fd input event; base method to be overridden.
Return nil to keep event source; else remove it."
  nil)

(defmethod handle-close ((fd-src fd-source))
  "Handle fd close event; base method to be overridden."
  nil)

(defclass fd-lambda (fd-source)
  ((input-fn :initarg :input-fn)
   (close-fn :initarg :close-fn :initform nil)))

(defmethod handle-input ((fd-fn fd-lambda))
  (with-slots (input-fn) fd-fn
    (funcall input-fn)))

(defmethod handle-close ((fd-fn fd-lambda))
  (with-slots (close-fn) fd-fn
    (when close-fn
      (funcall close-fn))))

(defclass timer-source ()
  ((deadline :initarg :deadline :accessor deadline)
   (priority :initarg :priority :initform most-positive-fixnum)))

(defmethod handle-timer ((timer-src timer-source))
  "Handle timer event; base method to be overridden.
Return updated deadline for next invocation, or nil to remove timer source."
  nil)

(defun timer-source-cmp (left right)
  "Timer sources are sorted primarily in ascending deadline order; sources
with identical deadlines are sorted in priority order (lowest value first)."
  (with-slots ((ld deadline) (lp priority)) left
    (with-slots ((rd deadline) (rp priority)) right
      (cond ((< ld rd) t)
            ((> ld rd) nil)
            (t (< lp rp))))))

(defclass deferred-source (timer-source)
  ((interval :initarg :interval :accessor interval)))

(defmethod init-deadline ((def-src deferred-source))
  (with-slots (deadline interval) def-src
    (setf deadline (+ (now) interval))))

(defmethod initialize-instance :after ((def-src deferred-source)
                                       &rest args &key)
  (with-slots (interval) def-src
    ;; convert interval from seconds to internal-time-units:
    (setf interval (s->tsdiff interval))))

(defclass deferred-lambda (deferred-source)
  ((fn :initarg :lambda)))

(defmacro make-deferred-lambda ((interval) &body body)
  `(make-instance 'deferred-lambda
                  :interval ,interval
                  :lambda (lambda () ,@body)))

(defmethod handle-timer ((def-fn deferred-lambda))
  (with-slots (fn) def-fn
    (funcall fn))
  nil)

(defun now ()
  (get-internal-real-time))

(defclass periodic-source (timer-source)
  ((deadline :initform (now))
   (interval :initarg :interval)))

(defmethod init-deadline ((pt-src periodic-source))
  (with-slots (deadline interval) pt-src
    (setf deadline (* interval (1+ (truncate (/ (now) interval)))))))

(defmethod next-deadline ((pt-src periodic-source))
  (with-slots (deadline interval) pt-src
    (incf deadline interval)
    (when (< deadline (now))
      (init-deadline pt-src))))

(defmethod initialize-instance :after ((pt-src periodic-source)
                                       &rest args &key)
  (with-slots (interval) pt-src
    ;; convert interval from seconds to internal-time-units:
    (setf interval (s->tsdiff interval))))

(defmethod handle-timer ((pt-src periodic-source))
  (with-slots (deadline interval) pt-src
    (if (on-interval-elapsed pt-src)
        (setf deadline nil)
        (next-deadline pt-src))
    deadline))

(defmethod on-interval-elapsed ((pt-src periodic-source))
  "Handle interval elapsed event; base method to be overridden.
Return nil to keep periodic source; else remove it."
  nil)

(defclass periodic-lambda (periodic-source)
  ((fn :initarg :lambda)))

(defmethod on-interval-elapsed ((periodic-fn periodic-lambda))
  (with-slots (fn) periodic-fn
    (funcall fn)))

(defclass idle-source () ())

(defmethod handle-idle ((idle-src idle-source))
  "Handle idle event; base method to be overridden.
Return nil to keep idle source; else remove it."
  nil)

(defclass idle-lambda (idle-source)
  ((fn :initarg :lambda)))

(defmethod handle-idle ((idle-fn idle-lambda))
  (with-slots (fn) idle-fn
    (funcall fn)))

(defclass event-loop ()
  ((fd-sources :initform nil)
   (timer-sources :initform nil)
   (idle-sources :initform nil)
   (exit-loop :initform nil)))

(defmethod add-source ((evl event-loop) (fd-src fd-source))
  (with-slots (fd-sources) evl
    (unless (member fd-src fd-sources)
      (push fd-src fd-sources))))

(defmethod %add-source ((evl event-loop) (timer-src timer-source))
  (with-slots (timer-sources) evl
    (unless (member timer-src timer-sources)
      (setf timer-sources
            (merge 'list (list timer-src) timer-sources #'timer-source-cmp)))))

(defmethod add-source ((evl event-loop) (timer-src timer-source))
  (%add-source evl timer-src))

(defmethod add-source ((evl event-loop) (def-src deferred-source))
  (init-deadline def-src)
  (call-next-method))

(defmethod add-source ((evl event-loop) (pt-src periodic-source))
  (init-deadline pt-src)
  (call-next-method))

(defmethod add-source ((evl event-loop) (idle-src idle-source))
  (with-slots (idle-sources) evl
    (unless (member idle-src idle-sources)
      (push idle-src idle-sources))))

(defmethod remove-source ((evl event-loop) (fd-src fd-source))
  (with-slots (fd-sources) evl
    (setf fd-sources (delete fd-src fd-sources))))

(defmethod remove-source ((evl event-loop) (timer-src timer-source))
  (with-slots (timer-sources) evl
    (setf timer-sources (delete timer-src timer-sources))))

(defmethod remove-source ((evl event-loop) (idle-src idle-source))
  (with-slots (idle-sources) evl
    (setf idle-sources (delete idle-src idle-sources))))

(defmethod clear-sources ((evl event-loop))
  (with-slots (fd-sources timer-sources idle-sources) evl
    (setf fd-sources nil
          timer-sources nil
          idle-sources nil)))

(defmethod next-deadline ((evl event-loop))
  (with-slots (timer-sources) evl
    (if timer-sources
        (deadline (car timer-sources))
        most-positive-fixnum)))

(defmethod exit ((evl event-loop))
  (with-slots (exit-loop) evl
    (setf exit-loop t)))

(defun tsdiff->s (tsdiff)
  (/ tsdiff internal-time-units-per-second))

(defun tsdiff->ms (tsdiff)
  (* 1000 (tsdiff->s tsdiff)))

(defun s->tsdiff (seconds)
  (* seconds internal-time-units-per-second))

(defmethod run ((evl event-loop))
  (with-slots (fd-sources timer-sources idle-sources exit-loop) evl
    (loop until exit-loop do
      (let* ((timeout-ms (if idle-sources 0 1000)))

        (when (and timer-sources (not idle-sources))
          (let ((now-ts (now))
                (dl (next-deadline evl)))
            (setf timeout-ms
                  (if (<= dl now-ts)
                      0
                      (truncate (tsdiff->ms (- dl now-ts)))))))

        (let* ((fd-evts (mapcar #'get-fd-event fd-sources))
               (fd-revts (posix:poll fd-evts timeout-ms)))
          (loop for (fd . revts) in fd-revts do
            (let ((fd-src (find fd fd-sources :key #'fd)))
              (cond ((null fd-src)
                     ;; Source removed - do nothing
                     )
                    ((or (member :err revts) (member :hup revts))
                     (handle-close fd-src)
                     (remove-source evl fd-src))
                    ((member :in revts)
                     (when (handle-input fd-src)
                       (handle-close fd-src)
                       (remove-source evl fd-src)))
                    (t
                     (error "fd=~A: unhandled revts=~A~%" fd revts))))))

        (loop while (<= (next-deadline evl) (now)) do
          (let* ((timer-src (pop timer-sources))
                 (new-dl (handle-timer timer-src)))
            (when new-dl
              (setf (deadline timer-src) new-dl)
              (%add-source evl timer-src))))

        (setf idle-sources (remove-if #'handle-idle idle-sources))))

    (setf exit-loop nil)))


;; A specific event loop for Barium applications

(defvar *event-loop* (make-instance 'event-loop))
(defvar *event-count* 0)
(defvar *frame-count* 0)

(defun add-event-source (source)
  (add-source *event-loop* source))

(defun remove-event-source (source)
  (remove-source *event-loop* source))

(defun clear-event-sources ()
  (clear-sources *event-loop*))

(defun exit-loop ()
  (exit *event-loop*))

(defparameter *report-interval* 10)
(defparameter *frames-per-second* 60)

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

(defun do-redraw ()
  (loop while *redraw-list* do
    (draw (pop *redraw-list*))))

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
    (if (null (car *grabstack*))
        w
        (containing-widget (car *grabstack*) w w))))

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

(defun get-widget-for-foreign (xwin)
  (gethash xwin *foreign-widget-table*))

(defmacro with-widget-for-foreign ((win w) &body body)
  `(let ((,w (get-widget-for-foreign ,win)))
     (when ,w
       ,@body)))

(defun update-last-event-time (time)
  (setf *last-event-time* (max time *last-event-time*)))

(defun process-pending ()
  (process-events *dpy*)

  ;; Perform pending grid & geometry operations
  (do-grid-layout)
  (do-grid-resize)
  (do-set-geometry)

  ;; Destroy queued widgets
  (do-destroy)
  nil)

(defclass x11-fd-source (fd-source)
  ())

(defmethod handle-input ((x11-fd-src x11-fd-source))
  (process-pending))

(defclass frame-source (periodic-source)
  ())

(defmethod on-interval-elapsed ((frame-src frame-source))
  (do-redraw)
  (incf *frame-count*)
  (process-pending))

(defclass report-source (periodic-source)
  ((last-report-ts :initform (now))))

(defmethod on-interval-elapsed ((report-src report-source))
  (with-slots (last-report-ts) report-src
    (let* ((now-ts (now))
           (dt (tsdiff->s (- now-ts last-report-ts)))
           (eps (/ *event-count* dt))
           (fps (/ *frame-count* dt)))
      (format *terminal-io*
              "~&~:D widgets; ~:D cached TEs; ~:D events; ~:D frames in ~3,2F s = ~4,1F/s (~4,1F FPS)~%"
              (hash-table-count *widget-table*)
              (hash-table-count *text-extents-cache*)
              *event-count* *frame-count* dt eps fps)
      (setf *event-count* 0
            *frame-count* 0
            last-report-ts now-ts)))
  nil)

(defun process-events (dpy)
  (loop while (xlib:pending dpy) do
    (incf *event-count*)
    (xlib:event-case (dpy evt)
      (:client-message (win message-type format data)
       (let ((wm-protos (intern-atom :WM_PROTOCOLS))
             (wm-del-win (intern-atom :WM_DELETE_WINDOW))
             (wm-take-focus (intern-atom :WM_TAKE_FOCUS)))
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
      (:property-notify (win atom time state)
       (update-last-event-time time)
       (with-widget (win w)
         (on-event w (make-property-notify-event :win win :atom atom :state state)))
       (with-widget-for-foreign (win w)
         (on-event w (make-property-notify-event :win win :atom atom :state state))))
      (:selection-clear (win selection time)
       (update-last-event-time time)
       (with-widget (win w)
         (on-event w (make-selection-clear-event :selection selection))))
      (:selection-notify (requestor selection target property time)
       (update-last-event-time time)
       (with-widget (requestor w)
         (on-event w (make-selection-notify-event
                      :selection selection :target target :property property))))
      (:selection-request (owner requestor selection target property time)
       (update-last-event-time time)
       (with-widget (owner w)
         (on-event w (make-selection-request-event
                      :requestor requestor :selection selection
                      :target target :property property))))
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

(defun post-cleanup ()
  (cond
    ((< 0 (hash-table-count *widget-table*))
     (do-destroy)
     (process-events *dpy*))
    (t
     (exit-loop))))

(defun event-loop ()
  (with-objects
      ((x11-fd (xlib:connection-number *dpy*))
       (*event-count* 0)
       (*frame-count* 0))
      ((x11-fd-src x11-fd-source :fd x11-fd)
       (frame-src frame-source :interval (/ 1 *frames-per-second*))
       (tex-gc-src periodic-lambda :interval *text-extents-cache-gc-interval*
                                   :lambda #'gc-text-extents-cache)
       (cleanup-src idle-lambda :lambda (lambda () (post-cleanup))))

    (add-event-source x11-fd-src)
    (add-event-source frame-src)
    (add-event-source tex-gc-src)

    (when (and (boundp '*report-interval*) *report-interval*)
      (with-objects ()
          ((report-src report-source :interval *report-interval*))
        (add-event-source report-src)))

    (run *event-loop*)

    ;; Done with main loop
    (remove-event-source frame-src)

    ;; Destroy all top-level windows
    (loop for w being the hash-values of *widget-table* do
      (when (eq (class-name (class-of w)) 'window)
        (queue-destroy w)))

    ;; Process remaining events & clean up
    (add-event-source cleanup-src)
    (run *event-loop*)
    (clear-event-sources)))
