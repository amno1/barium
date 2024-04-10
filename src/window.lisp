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
(defclass top-window (widget kbd-arbiter)
  ((title :initarg :title :accessor window-title)
   (destroy-on-close-p :initarg :destroy-on-close-p :accessor destroy-on-close-p)
   (exit-on-close-p :initarg :exit-on-close-p :accessor exit-on-close-p)
   (grid :initform nil :accessor grid)))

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
       (background #xd9d9d9) (title "barium")
       (destroy-on-close-p *destroy-on-close-p*)
       (exit-on-close-p *exit-on-close-p*)
       (event-flags '(:structure-notify-mask
                      :exposure-mask
                      :enter-window-mask
                      :leave-window-mask
                      :focus-change-mask
                      :key-press-mask
                      :key-release-mask
                      :button-press-mask
                      :button-release-mask)))

  (let* ((base-width (or width 16))
         (base-height (or height 16))
         (root (make-instance 'root-window :xwin (context-root *context*))))

    (setf (getf args :parent) root
          (getf args :x) (resolve-x x base-width)
          (getf args :y) (resolve-y y base-height)
          (getf args :base-width) base-width
          (getf args :base-height) base-height
          (getf args :req-width) width
          (getf args :req-height) height
          (getf args :background) (resolve-background background)
          (getf args :title) title
          (getf args :event-flags) event-flags
          (getf args :destroy-on-close-p) destroy-on-close-p
          (getf args :exit-on-close-p) exit-on-close-p)
    (apply #'call-next-method win args)))

(defmethod initialize-instance :after
    ((win top-window)
     &key title)

  (xlib:store-name (context-dpy *context*) (widget-xwin win) title)
  (xlib:set-wm-protocols (context-dpy *context*) (widget-xwin win)
                         (list "WM_DELETE_WINDOW"))

  (setf (grid win) (make-instance 'grid :owner win)))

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
      (set-x win x)
      (set-y win y)
      (setf (base-width win) width
            (base-height win) height)
      (set-geometry win))))

;; Accept whatever position
(defmethod on-event :before ((win top-window) (e relocate-event))
  (with-slots (x y) e
    (setf (req-x win) x
          (req-y win) y)))

(defmethod on-event :before ((win top-window) (e resize-event))
  (on-event (grid win) e))

(defmethod on-event :after ((win top-window) (e close-event))
  (when (destroy-on-close-p win)
    (queue-destroy win))
  (when (exit-on-close-p win)
    (exit-loop)))

(defmethod close-window ((win top-window))
  (on-event win (make-close-event)))
