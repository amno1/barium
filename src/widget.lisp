;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defvar *widget-table* nil)

;; For certain class of events (property-notify), widgets might be
;; interested in events on other X widgets (either part of the same X
;; client, or a different one). This table assigns foreign X widget
;; ids to widgets interested in their events, so the event-loop can
;; dispatch these foreign-widget events.
(defvar *foreign-widget-table* nil)

(defclass widget (event-source)
  ((xwin :initarg :xwin :accessor widget-xwin)
   (xic :initform nil :accessor widget-xic)
   (event-flags :initform nil :initarg :event-flags :accessor widget-event-flags)
   (mapped :initform nil :accessor widget-mapped)
   (parent :initarg :parent :accessor widget-parent)
   (children :initform nil :accessor widget-children)
   (x :initarg :x :accessor widget-x)
   (y :initarg :y :accessor widget-y)
   (req-x :initform nil :initarg :req-x :accessor req-x)
   (req-y :initform nil :initarg :req-y :accessor req-y)
   (width :initarg :width :accessor widget-width)
   (height :initarg :height :accessor widget-height)
   (base-width :initform nil :initarg :base-width :accessor base-width)
   (base-height :initform nil :initarg :base-height :accessor base-height)
   (req-width :initform nil :initarg :req-width :accessor req-width)
   (req-height :initform nil :initarg :req-height :accessor req-height)
   (background :initarg :background :accessor widget-background)
   (last-button-event :initform nil)))

(defmethod print-slots ((w widget) stream)
  (with-slots (xwin parent x y width height background) w
    (format stream "XWIN=~A PARENT=~A ~Ax~A at ~Ax~A BACKGROUND=~A"
            xwin parent width height x y background)))

(defmethod print-object ((w widget) stream)
  (print-unreadable-object (w stream :type t :identity t)
    (print-slots w stream)))

(defmethod initialize-instance :around
    ((w widget)
     &rest args
     &key (x 0) (y 0) parent req-x req-y width height base-width base-height
       background (border-width 0) (border-color #x000000) depth visual colormap
       event-flags)

  (unless parent (error "Widget without parent!"))

  (let* ((bg (resolve-background background parent))
         (evf (union event-flags '(:structure-notify-mask
                                   :exposure-mask))))
    (setf (getf args :x) x
          (getf args :y) y
          (getf args :req-x) (or req-x x)
          (getf args :req-y) (or req-y y)
          (getf args :width) (or width base-width 1)
          (getf args :height) (or height base-height 1)
          (getf args :base-width) (or base-width width 1)
          (getf args :base-height) (or base-height height 1)
          (getf args :req-width) width
          (getf args :req-height) height
          (getf args :background) bg
          (getf args :border-width) border-width
          (getf args :border-color) border-color
          (getf args :depth) (or depth (xlib:default-depth *dpy* 0))
          (getf args :visual) (or visual (xlib:default-visual *dpy* 0))
          (getf args :colormap) (or colormap (xlib:default-colormap *dpy* 0))
          (getf args :event-flags) evf))
  (apply #'call-next-method w args))

(defmethod add-child-hook ((w widget) (child widget))
  ;; empty by default
  )

(defvar *add-child-hook* #'add-child-hook)

(defmethod remove-child-hook ((w widget) (child widget))
  ;; empty by default
  )

(defmethod initialize-instance :after
    ((w widget)
     &key parent x y width height base-width base-height
       border-width border-color depth visual colormap
       backing-pixel override-redirect event-flags)
  (let ((xwid (xlib:create-window *dpy* (widget-xwin parent)
               x y (or width base-width 1) (or height base-height 1)
               backing-pixel border-width border-color
               depth visual colormap override-redirect event-flags)))
    (setf (widget-xwin w) xwid
          (gethash xwid *widget-table*) w)
    (when (typep parent 'widget)
      (push w (widget-children parent)))
    (when *add-child-hook*
      (funcall *add-child-hook* parent w))))

;; Getters for user code for insulation from setf-able slots
(defmethod get-x ((w widget))
  (widget-x w))

(defmethod get-y ((w widget))
  (widget-y w))

(defmethod get-width ((w widget))
  (widget-width w))

(defmethod get-height ((w widget))
  (widget-height w))

;; User code calls these for managing a fixed layout, or top-level window
(defmethod move ((w widget) x y &optional relative)
  (if relative
      (let ((cur-x (widget-x w))
            (cur-y (widget-y w)))
        (set-x w (+ cur-x x))
        (set-y w (+ cur-y y)))
      (progn
        (set-x w x)
        (set-y w y))))

(defmethod resize ((w widget) width height &optional relative)
  (if relative
      (let ((cur-width (widget-width w))
            (cur-height (widget-height w)))
        (set-width w (+ cur-width width))
        (set-height w (+ cur-height height)))
      (progn
        (set-width w width)
        (set-height w height))))

(defmethod set-x ((w widget) x)
  (setf (req-x w) x))

(defmethod set-y ((w widget) y)
  (setf (req-y w) y))

(defmethod set-width ((w widget) width)
  (setf (req-width w) width))

(defmethod set-height ((w widget) height)
  (setf (req-height w) height))

;; Target represents our desired (but not necessarily attained) geometry
(defmethod target-width ((w widget))
  (or (req-width w) (base-width w)))

(defmethod target-height ((w widget))
  (or (req-height w) (base-height w)))

;; Perform geometry change (triggered from event loop on queued requests)
;; N.B.: these are not to be used directly by widget or user code!
(defmethod set-size ((w widget))
  (xlib:resize-window *dpy* (widget-xwin w)
                      (truncate (max 1 (target-width w)))
                      (truncate (max 1 (target-height w)))))

(defmethod set-position ((w widget))
  (xlib:move-window *dpy* (widget-xwin w)
                    (truncate (req-x w))
                    (truncate (req-y w))))

(defmethod set-geometry ((w widget))
  (xlib:set-geometry *dpy* (widget-xwin w)
                     (truncate (req-x w))
                     (truncate (req-y w))
                     (truncate (max 1 (target-width w)))
                     (truncate (max 1 (target-height w)))))

(defmethod set-base-size ((w widget) width height)
  (setf (base-width w) width
        (base-height w) height))

(defmethod (setf base-width) (nw (w widget))
  (let ((new-width (truncate (max 1 nw))))
    (unless (equal (base-width w) new-width)
      (setf (slot-value w 'base-width) new-width)
      (queue-set-size w)
      (emit w :base-width-changed))))

(defmethod (setf base-height) (nh (w widget))
  (let ((new-height (truncate (max 1 nh))))
    (unless (equal (base-height w) new-height)
      (setf (slot-value w 'base-height) new-height)
      (queue-set-size w)
      (emit w :base-height-changed))))

(defmethod (setf req-width) (new-width (w widget))
  (setf (slot-value w 'req-width) new-width)
  (queue-set-size w))

(defmethod (setf req-height) (new-height (w widget))
  (setf (slot-value w 'req-height) new-height)
  (queue-set-size w))

(defmethod (setf req-x) (new-x (w widget))
  (setf (slot-value w 'req-x) new-x)
  (queue-set-position w))

(defmethod (setf req-y) (new-y (w widget))
  (setf (slot-value w 'req-y) new-y)
  (queue-set-position w))

(defmethod set-cursor ((w widget) shape)
  (let ((cursor (or (gethash shape *cursors*)
                    (setf (gethash shape *cursors*)
                          (xlib:create-font-cursor *dpy* shape)))))
    (xlib:define-cursor *dpy* (widget-xwin w) cursor)))

(defmethod unset-cursor ((w widget))
  (xlib:undefine-cursor *dpy* (widget-xwin w)))

(defmethod get-background ((w widget))
  (widget-background w))

(defmethod set-background ((w widget) background)
  (setf (widget-background w) background)
  (redraw w))

(defmethod redraw ((w widget))
  (queue-redraw w))

(defun map-widget (w)
  (xlib:map-window *dpy* (widget-xwin w))
  (xlib:map-subwindows *dpy* (widget-xwin w)))

(defmethod show ((w widget))
  (map-widget w))

(defmethod hide ((w widget))
  (xlib:unmap-subwindows *dpy* (widget-xwin w))
  (xlib:unmap-window *dpy* (widget-xwin w)))

(defmethod focus ((w widget))
  (when (widget-mapped w)
    (xlib:set-input-focus *dpy* (widget-xwin w) *last-event-time*)))

;; This violates the ICCCM which explicitly forbids clients from using
;; XSetInputFocus with CurrentTime in the time field. However, this is
;; only used where we need to immediately override the widget that got
;; focused, in reaction to a focus-in event. This is the only way to
;; ensure that our request won't be ignored by X.
(defmethod focus-recklessly ((w widget))
  (when (widget-mapped w)
    (xlib:set-input-focus *dpy* (widget-xwin w))))

(defmethod destroy-widget ((w widget))
  (queue-destroy w))

(defmethod destroy ((w widget))
  (on-event w (make-destroy-notify-event)))

;; These are here to provide a fallback implementation,
;; but widgets will want to specialize on them.
(defmethod draw ((w widget)))

(defmethod draw :after ((w widget))
  (emit w :draw))

(defmethod on-event ((w widget) evt))

;; Events and relevant other callbacks are made available to listeners
(defmethod on-event :after ((w widget) evt)
  (emit w evt))

;; These will probably not need to be specialized for widget classes:
(defmethod on-event ((w widget) (e configure-notify-event))
  (let ((current-x (widget-x w))
        (current-y (widget-y w))
        (current-width (widget-width w))
        (current-height (widget-height w)))
    (with-slots (x y width height) e
      ;; First, unconditionally update the widget slots:
      (setf (widget-x w) x
            (widget-y w) y
            (widget-width w) width
            (widget-height w) height)
      ;; Then, invoke the relocate handler if the location really changed:
      (when (or (/= x current-x) (/= y current-y))
        (on-event w (make-relocate-event :x x :y y)))
      ;; Then, invoke the resize handler if the size really changed:
      (when (or (/= width current-width) (/= height current-height))
        (on-event w (make-resize-event :width width :height height))))))

(defmethod on-event :after ((w widget) (e resize-event))
  (emit w :resized))

(defmethod on-event ((w widget) (e destroy-notify-event))
  (let ((parent (widget-parent w)))
    (remove-child-hook parent w)
    (when (typep parent 'widget)
      (setf (widget-children parent) (delete w (widget-children parent)))))
  ;; N.B.: the children are detached first, so that they need not remove
  ;; themselves from our list one by one. A child may also have been
  ;; destroyed by the time we get to it, e.g., by the destroy-notify-event
  ;; handler of a sibling.
  (let ((children (reverse (widget-children w))))
    (setf (widget-children w) nil)
    (dolist (child children)
      (when (widget-xwin child)
        (on-event child e))))

  (xlib:unmap-subwindows *dpy* (widget-xwin w))
  (xlib:unmap-window *dpy* (widget-xwin w))
  (xlib:destroy-window *dpy* (widget-xwin w))
  (when (widget-xic w)
    (xlib:destroy-ic (widget-xic w)))

  (unqueue-widget w)
  (remhash (widget-xwin w) *widget-table*)
  (setf (widget-xwin w) nil))

;; Let the input method know which input context has keyboard focus
(defmethod on-event :before ((w widget) (e focus-in-event))
  (when (widget-xic w)
    (xlib:set-ic-focus (widget-xic w))))

(defmethod on-event :before ((w widget) (e focus-out-event))
  (when (widget-xic w)
    (xlib:unset-ic-focus (widget-xic w))))

(defmethod on-event :before ((w widget) (e map-notify-event))
  (setf (widget-mapped w) t))

(defmethod on-event :before ((w widget) (e unmap-notify-event))
  (setf (widget-mapped w) nil))

(defmethod on-event ((w widget) (e exposure-event))
  (redraw w))

(defparameter *double-click-threshold-seconds* 0.4)
(defparameter *double-click-threshold*
  (* *double-click-threshold-seconds* internal-time-units-per-second))

(defmethod on-event :before ((w widget) (e button-press-event))
  (with-slots (last-button-event) w
    (when last-button-event
      (let ((lb-evt (car last-button-event))
            (lb-tsp (cdr last-button-event)))
        (with-slots (button x y) e
          (if (and (base:instance-of button-release-event lb-evt)
                   (< (get-internal-real-time)
                      (+ lb-tsp *double-click-threshold*))
                   (equal x (button-release-event-x lb-evt))
                   (equal y (button-release-event-y lb-evt))
                   (equal button (button-release-event-button lb-evt)))
              (setf (button-press-event-double e) t
                    last-button-event (cons e (get-internal-real-time)))
              (setf last-button-event nil)))))))

(defmethod on-event :before ((w widget) (e button-release-event))
  (with-slots (last-button-event) w
    (if last-button-event
        (let ((lb-evt (car last-button-event)))
          (with-slots (button) e
            (when (and (base:instance-of button-press-event lb-evt)
                       (equal button (button-press-event-button lb-evt)))
              (setf (button-release-event-double e) t
                    last-button-event nil))))
        (setf last-button-event (cons e (get-internal-real-time))))))

(defmethod on-event :around ((w widget) (e button-press-event))
  (divert-modal w
    (when (next-method-p)
      (call-next-method))))

(defmethod on-event :around ((w widget) (e button-release-event))
  (divert-modal w
    (when (next-method-p)
      (call-next-method))))

(defmethod on-event :around ((w widget) (e motion-notify-event))
  (divert-modal w
    (when (next-method-p)
      (call-next-method))))

(defmethod make-xic ((w widget))
  (let* ((style '(:preedit-nothing :status-nothing))
         (xic (xlib:create-ic *xim* style (widget-xwin w))))
    (setf (widget-xic w) xic)))

(defun update-input-grab ()
  (if (car *grabstack*)
      (let ((xwid (widget-xwin (car *grabstack*)))
            (evtmask (cffi:foreign-bitfield-value
                      'xlib::x-event-mask-flags '(:button-press-mask
                                                  :button-release-mask))))
        (xlib:grab-pointer *dpy* xwid t evtmask :async :async 0 0 0)
        (xlib:grab-keyboard *dpy* xwid t :async :async 0))
      (progn
        (xlib:ungrab-pointer *dpy* 0)
        (xlib:ungrab-keyboard *dpy* 0))))

(defmethod grab-input ((w widget))
  (unless (eq (car *grabstack*) w)
    (push w *grabstack*))
  (update-input-grab))

(defmethod ungrab-input ((w widget))
  (cond
    ;; Normal case:
    ((eq (car *grabstack*) w)
     (pop *grabstack*)
     (update-input-grab))
    ;; New grab was registered before ungrabbing the old one; discard old grab:
    ((eq (cadr *grabstack*) w)
     (let ((top (pop *grabstack*)))
       (pop *grabstack*)
       (push top *grabstack*)))
    (t
     (error "Invalid ungrab-input"))))

(defmethod get-toplevel-window ((w widget))
  (if (base:instance-of window w)
      (if (popup-for w)
          (get-toplevel-window (popup-for w))
          w)
      (get-toplevel-window (slot-value w 'parent))))

(defmethod select-input-on-foreign ((w widget) foreign-xwid event-flags)
  (xlib:select-input *dpy* foreign-xwid event-flags)
  (if event-flags
      (setf (gethash foreign-xwid *foreign-widget-table*) w)
      (remhash foreign-xwid *foreign-widget-table*)))

(defun forget-foreign-widget (foreign-xwid)
  "Stop dispatching events of `foreign-xwid', without making any X requests."
  (remhash foreign-xwid *foreign-widget-table*))

(defmethod add-event-flags ((w widget) plus-flags)
  (with-slots (event-flags xwin) w
    (setf event-flags (union event-flags plus-flags))
    (xlib:select-input *dpy* xwin event-flags)))

(defmethod remove-event-flags ((w widget) minus-flags)
  (with-slots (event-flags xwin) w
    (setf event-flags
          (remove-if #'(lambda (f) (member f minus-flags)) event-flags))
    (xlib:select-input *dpy* xwin event-flags)))
