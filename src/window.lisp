;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; The sole purpose of this object is to have something to pass to
;; widget as :parent when creating a top-level window, so widget can
;; get the X window object via widget-xwin.
(defclass root-window ()
  ((xwin :initarg :xwin :accessor widget-xwin)))

;; Default policy for top-level window close behaviour:
(defvar *destroy-on-close-p* t)
(defvar *exit-on-close-p* t)

;; Calling this 'window' results in an error:
;;   Cannot CHANGE-CLASS objects into CLASS metaobjects.
;; Why?
(defclass top-window (kbd-arbiter container)
  ((title :initarg :title :accessor window-title)
   (popup-for :initarg :popup-for :accessor popup-for)
   (destroy-on-close-p :initarg :destroy-on-close-p :accessor destroy-on-close-p)
   (exit-on-close-p :initarg :exit-on-close-p :accessor exit-on-close-p)))

(defmethod print-slots :after ((win top-window) stream)
  (with-slots (title) win
    (format stream " TITLE=~S" title)))

(defun resolve-background (bg)
  (case bg
    ((:random) (random #x1000000))
    (t bg)))

(defun resolve-x (x width)
  (case x
    ((:random) (random (- (context-width *context*) width)))
    ((:left) 0)
    ((:right) (- (context-width *context*) width))
    ((:center :middle) (round (/ (- (context-width *context*) width) 2)))
    (t x)))

(defun resolve-y (y height)
  (case y
    ((:random) (random (- (context-height *context*) height)))
    ((:top) 0)
    ((:bottom) (- (context-height *context*) height))
    ((:center :middle) (round (/ (- (context-height *context*) height) 2)))
    (t y)))

(defmethod initialize-instance :around
    ((win top-window)
     &rest args
     &key (x :center) (y :center) width height
       (background (get-prop-value :ui.widget.background))
       (title "barium")
       (destroy-on-close-p *destroy-on-close-p*)
       (exit-on-close-p *exit-on-close-p*)
       (popup-for nil)
       (override-redirect nil)
       event-flags)

  (let* ((base-width (or width 16))
         (base-height (or height 16))
         (root (make-instance 'root-window :xwin (context-root *context*)))
         (ored (if popup-for t override-redirect))
         (evf (union event-flags '(:enter-window-mask
                                   :leave-window-mask
                                   :focus-change-mask
                                   :key-press-mask
                                   :key-release-mask
                                   :button-press-mask
                                   :button-release-mask))))

    (setf (getf args :parent) root
          (getf args :x) (resolve-x x base-width)
          (getf args :y) (resolve-y y base-height)
          (getf args :base-width) base-width
          (getf args :base-height) base-height
          (getf args :req-width) width
          (getf args :req-height) height
          (getf args :background) (resolve-background background)
          (getf args :title) title
          (getf args :popup-for) popup-for
          (getf args :override-redirect) ored
          (getf args :event-flags) evf
          (getf args :destroy-on-close-p) destroy-on-close-p
          (getf args :exit-on-close-p) exit-on-close-p)
    (apply #'call-next-method win args)))

(defmethod initialize-instance :after
    ((win top-window)
     &key parent title x y
       popup-for transient-for)

  (set-title win title)
  (let ((dpy (context-dpy *context*))
        (xwin (widget-xwin win)))
    (xlib:set-wm-protocols dpy xwin (list "WM_DELETE_WINDOW" "WM_TAKE_FOCUS"))
    (xlib:set-wm-hints dpy xwin :input nil :initial-state :normal)
    (when (or popup-for transient-for)
      (setf (destroy-on-close-p win) t
            (exit-on-close-p win) nil))
    (when popup-for
      (let ((tcoords (xlib:translate-coordinates
                      dpy (widget-xwin popup-for)
                      (widget-xwin parent) x y)))
        (set-x win (getf tcoords :x))
        (set-y win (getf tcoords :y))
        (set-geometry win)))
    (when transient-for
      (xlib:set-transient-for-hint dpy xwin (widget-xwin transient-for)))))

(defmethod set-title ((win top-window) new-title)
  (with-slots (xwin title) win
    (setf title new-title)
    (xlib:store-name (context-dpy *context*) xwin title)))

(defmethod raise ((win top-window))
  (xlib:raise-window (context-dpy *context*) (widget-xwin win))
  (focus win))

(defmethod set-background :after ((win top-window) background)
  (hide win)
  (xlib:set-window-background (context-dpy *context*) (widget-xwin win)
                              background)
  (show win))

(defmethod on-event :before ((win top-window) (e map-notify-event))
  (when (grid-widgets (grid win))
    (let* ((width (base-width (grid win)))
           (height (base-height (grid win)))
           (x (round (/ (- (context-width *context*) width) 2)))
           (y (round (/ (- (context-height *context*) height) 2))))
      (unless (popup-for win)
        (set-x win x)
        (set-y win y))
      (setf (base-width win) width
            (base-height win) height)
      (set-geometry win)))
  (when (popup-for win)
    (grab-input win)))

;; Accept whatever position
(defmethod on-event :before ((win top-window) (e relocate-event))
  (with-slots (x y) e
    (setf (req-x win) x
          (req-y win) y)))

(defmethod on-event :after ((win top-window) (e close-event))
  (with-slots (popup-for destroy-on-close-p exit-on-close-p) win
    (when popup-for
      (ungrab-input win)
      (focus popup-for))
    (when destroy-on-close-p
      (queue-destroy win))
    (when exit-on-close-p
      (exit-loop))))

(defmethod close-window ((win top-window))
  (on-event win (make-close-event)))
