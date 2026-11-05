;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; The sole purpose of this object is to have something to pass to
;; widget as :parent when creating a top-level window, so widget can
;; get the X window object via widget-xwin.
(defclass root-window ()
  ((xwin :initarg :xwin :accessor widget-xwin)))

(defmethod add-child-hook ((r root-window) (child widget))
  ;; empty
  )
(defmethod remove-child-hook ((r root-window) (child widget))
  ;; empty
  )

;; Default policy for top-level window close behaviour:
(defvar *destroy-on-close-p* t)
(defvar *exit-on-close-p* t)

(defclass window (kbd-arbiter container)
  ((title :initarg :title :accessor window-title)
   (x-align :initarg :x-align :accessor window-x-align)
   (y-align :initarg :y-align :accessor window-y-align)
   (modal-p :initarg :modal-p :reader modal-p)
   (popup-for :initarg :popup-for :reader popup-for)
   (transient-for :initarg :transient-for :reader transient-for)
   (destroy-on-close-p :initarg :destroy-on-close-p :accessor destroy-on-close-p)
   (exit-on-close-p :initarg :exit-on-close-p :accessor exit-on-close-p)
   (size-hints :initform (xlib:make-size-hints :win-gravity :north-west))))

(defmethod print-slots :after ((win window) stream)
  (with-slots (title) win
    (format stream " TITLE=~S" title)))

(defun resolve-x (x width)
  (case x
    ((:random) (random (max 1 (- (display-width) width))))
    ((:left nil) 0)
    ((:right) (- (display-width) width))
    ((:center :middle) (round (/ (- (display-width) width) 2)))
    (t x)))

(defun resolve-y (y height)
  (case y
    ((:random) (random (max 1 (- (display-height) height))))
    ((:top nil) 0)
    ((:bottom) (- (display-height) height))
    ((:center :middle) (round (/ (- (display-height) height) 2)))
    (t y)))

(defmethod initialize-instance :around
    ((win window)
     &rest args
     &key (x :center) (y :middle) (x-align x) (y-align y)
       width height (title "barium")
       (modal-p nil) (destroy-on-close-p *destroy-on-close-p*)
       (exit-on-close-p *exit-on-close-p*)
       (popup-for nil) (transient-for nil)
       (override-redirect nil)
       background event-flags)

  (let* ((base-width (or width 16))
         (base-height (or height 16))
         (root (make-instance 'root-window :xwin *root-window*))
         (bg (resolve-background background root))
         (ored (if popup-for t override-redirect))
         (evf (union event-flags '(:enter-window-mask
                                   :leave-window-mask
                                   :focus-change-mask
                                   :key-press-mask
                                   :key-release-mask
                                   :button-press-mask
                                   :button-release-mask))))

    (when popup-for
      (let ((tcoords (xlib:translate-coordinates
                      *dpy* (widget-xwin popup-for) *root-window* x y)))
        (setf x (getf tcoords :x)
              y (getf tcoords :y))))

    (setf (getf args :parent) root
          (getf args :x) (resolve-x x base-width)
          (getf args :y) (resolve-y y base-height)
          (getf args :x-align) x-align
          (getf args :y-align) y-align
          (getf args :base-width) base-width
          (getf args :base-height) base-height
          (getf args :req-width) width
          (getf args :req-height) height
          (getf args :title) title
          (getf args :modal-p) modal-p
          (getf args :popup-for) popup-for
          (getf args :transient-for) transient-for
          (getf args :override-redirect) ored
          (getf args :event-flags) evf
          (getf args :destroy-on-close-p) destroy-on-close-p
          (getf args :exit-on-close-p) exit-on-close-p
          (getf args :background) bg
          (getf args :backing-pixel) bg)
    (apply #'call-next-method win args)))

(defmethod initialize-instance :after
    ((win window)
     &key title popup-for transient-for)

  (set-title win title)
  (with-slots (xwin) win
    (xlib:set-wm-protocols *dpy* xwin (list (intern-atom :WM_DELETE_WINDOW)
                                            (intern-atom :WM_TAKE_FOCUS)))
    (xlib:set-wm-hints *dpy* xwin :input t :initial-state :normal)

    (when (modal-p win)
      (push win *modal-stack*))
    (when (or popup-for transient-for)
      (setf (destroy-on-close-p win) t
            (exit-on-close-p win) nil))
    (when transient-for
      (xlib:set-transient-for-hint *dpy* xwin (widget-xwin transient-for)))))

(defmethod resolve-modal ((win window))
  "Return the currently active modal window if one exists and we are not a
descendant (popup or transient, direct or indirect) of it, else nil."
  (when *modal-stack*
    (let ((active-modal (car *modal-stack*)))
      (cond
        ((eq win active-modal)
         nil)
        ((popup-for win)
         (resolve-modal (popup-for win)))
        ((transient-for win)
         (resolve-modal (transient-for win)))
        (t
         active-modal)))))

(defmethod set-title ((win window) new-title)
  (with-slots (xwin title) win
    (setf title new-title)
    (xlib:store-name *dpy* xwin title)))

(defmethod raise ((win window) &optional recklessly)
  (when (widget-xwin win)
    (xlib:raise-window *dpy* (widget-xwin win))
    (if recklessly
        (focus-recklessly win)
        (focus win))))

;; N.B.: Top-level windows are mapped from the event loop, after any pending
;; layout and geometry changes have been performed. Mapping them right away
;; would briefly show them with their initial (placeholder) size.
(defmethod show ((win window))
  (queue-map win))

(defmethod hide :before ((win window))
  (setf *map-list* (delete win *map-list*)))

(defmethod set-background :after ((win window) background)
  (hide win)
  (xlib:set-window-background *dpy* (widget-xwin win) background)
  (show win))

(defmethod update-size-hints ((win window) &rest args)
  (with-slots (size-hints) win
    (setf size-hints (apply #'xlib:merge-size-hints size-hints args))
    (xlib:set-wm-normal-hints *dpy* (widget-xwin win) size-hints)))

(defmethod set-base-size ((win window) width height)
  (call-next-method)
  (update-size-hints win :min-width width :min-height height))

(defmethod on-event :before ((win window) (e map-notify-event))
  (let* ((width (or (req-width win) (base-width win)))
         (height (or (req-height win) (base-height win)))
         (x (widget-x win))
         (y (widget-y win)))

    ;; Random positions are already resolved. For anything else, finalize
    ;; based on a better knowledge of our initial size.
    (with-slots (x-align y-align) win
      (unless (eq x-align :random)
        (setf x (resolve-x x-align width)))
      (unless (eq y-align :random)
        (setf y (resolve-y y-align height))))

    (unless (popup-for win) ; set our resolved, final position
      (setf (slot-value win 'x) x (slot-value win 'req-x) x
            (slot-value win 'y) y (slot-value win 'req-y) y)
      (queue-set-position win)
      (update-size-hints win :x x :y y
                             :min-width (base-width win)
                             :min-height (base-height win)))

    (when (popup-for win) ; no configure-notify will come from WM; do it here:
      (setf (widget-width win) width
            (widget-height win) height)
      (queue-grid-resize (grid win))))

  (when (popup-for win)
    (grab-input win)))

;; Accept whatever size by updating WM_SIZE_HINTS
(defmethod on-event :before ((win window) (e resize-event))
  (with-slots (width height) e
    (update-size-hints win :width width :height height)))

;; Accept whatever position by updating WM_SIZE_HINTS
(defmethod on-event :before ((win window) (e relocate-event))
  (with-slots (x y) e
    (update-size-hints win :x x :y y)))

;; Override widget's target-width so manually set size does not decrease
(defmethod target-width ((win window))
  (or (req-width win) (max (base-width win) (widget-width win))))

;; Override widget's target-height so manually set size does not decrease
(defmethod target-height ((win window))
  (or (req-height win) (max (base-height win) (widget-height win))))

(defmethod on-event :after ((win window) (e close-event))
  (when (or (null *grabstack*) (eq win (car *grabstack*)))
    (with-slots (mapped popup-for modal-p destroy-on-close-p exit-on-close-p) win
      (when popup-for
        (when mapped
          (ungrab-input win))
        (focus popup-for))
      (when modal-p
        (setf *modal-stack* (delete win *modal-stack*)))
      (when destroy-on-close-p
        (when (widget-xwin win)
          (queue-destroy win))
        (xlib:set-input-focus *dpy* *root-window* *last-event-time*))
      (when exit-on-close-p
        (exit-loop)))))

(defmethod close-window ((win window))
  (on-event win (make-close-event)))
