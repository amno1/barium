(in-package #:barium)

(defvar *widget-table* nil)

(defclass widget ()
  ((xwin :initarg :xwin :accessor widget-xwin)
   (xic :initform nil :accessor widget-xic)
   (mapped :initform nil :accessor widget-mapped)
   (parent :initarg :parent :accessor widget-parent)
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
   (listeners :initform (make-hash-table :test 'eq) :accessor listeners)))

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
     &key (x 0) (y 0) req-x req-y (width 1) (height 1) base-width base-height
       background (border-width 0) (border-color #x000000) depth visual colormap
       event-flags)

  (let* ((dpy (context-dpy *context*))
         (evf (union event-flags '(:structure-notify-mask
                                   :exposure-mask))))
    (setf (getf args :x) x
          (getf args :y) y
          (getf args :req-x) (or req-x x)
          (getf args :req-y) (or req-y y)
          (getf args :width) (or width base-width)
          (getf args :height) (or height base-height)
          (getf args :base-width) (or base-width width)
          (getf args :base-height) (or base-height height)
          (getf args :background) (or background
                                      (get-prop-value :ui.widget.background))
          (getf args :border-width) border-width
          (getf args :border-color) border-color
          (getf args :depth) (or depth (xlib:default-depth dpy 0))
          (getf args :visual) (or visual (xlib:default-visual dpy 0))
          (getf args :colormap) (or colormap (xlib:default-colormap dpy 0))
          (getf args :event-flags) evf))
  (apply #'call-next-method w args))

(defmethod initialize-instance :after
    ((w widget)
     &key parent x y width height base-width base-height
       background border-width border-color depth visual colormap
       override-redirect event-flags)
  (let ((xwid (xlib:create-window
               (context-dpy *context*) (widget-xwin parent)
               x y (or width base-width) (or height base-height)
               background border-width border-color
               depth visual colormap override-redirect event-flags)))
    (setf (widget-xwin w) xwid
          (gethash xwid *widget-table*) w)))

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
  ;; anchor current width and height
  (let ((geom (xlib:get-geometry (context-dpy *context*) (widget-xwin w))))
    (setf (slot-value w 'req-width) (getf geom :width)
          (slot-value w 'req-height) (getf geom :height))
    ;; set new origin
    (if relative
        (let ((cur-x (widget-x w))
              (cur-y (widget-y w)))
          (set-x w (+ cur-x x))
          (set-y w (+ cur-y y)))
        (progn
          (set-x w x)
          (set-y w y)))))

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
(defmethod set-geometry ((w widget))
  (xlib:set-geometry (context-dpy *context*) (widget-xwin w)
                     (max 0 (req-x w)) (max 0 (req-y w))
                     (max 1 (target-width w)) (max 1 (target-height w))))

(defmethod (setf base-width) (new-width (w widget))
  (unless (equal (base-width w) new-width)
    (setf (slot-value w 'base-width) new-width)
    (when (/= (target-width w) (widget-width w))
      (queue-set-geometry w))
    (emit w :base-width-changed)))

(defmethod (setf base-height) (new-height (w widget))
  (unless (equal (base-height w) new-height)
    (setf (slot-value w 'base-height) new-height)
    (when (/= (target-height w) (widget-height w))
      (queue-set-geometry w))
    (emit w :base-height-changed)))

(defmethod (setf req-width) (new-width (w widget))
  (setf (slot-value w 'req-width) new-width)
  (when (/= (target-width w) (widget-width w))
    (queue-set-geometry w)))

(defmethod (setf req-height) (new-height (w widget))
  (setf (slot-value w 'req-height) new-height)
  (when (/= (target-height w) (widget-height w))
    (queue-set-geometry w)))

(defmethod (setf req-x) (new-x (w widget))
  (setf (slot-value w 'req-x) new-x)
  (when (/= new-x (widget-x w))
    (queue-set-geometry w)))

(defmethod (setf req-y) (new-y (w widget))
  (setf (slot-value w 'req-y) new-y)
  (when (/= new-y (widget-y w))
    (queue-set-geometry w)))

(defmethod set-cursor ((w widget) shape)
  (let* ((dpy (context-dpy *context*))
         (cursor (xlib:create-font-cursor dpy shape)))
    (xlib:define-cursor dpy (widget-xwin w) cursor)))

(defmethod unset-cursor ((w widget))
  (let* ((dpy (context-dpy *context*)))
    (xlib:undefine-cursor dpy (widget-xwin w))))

(defmethod get-background ((w widget))
  (widget-background w))

(defmethod set-background ((w widget) background)
  (setf (widget-background w) background)
  (redraw w))

(defmethod redraw ((w widget))
  (queue-redraw w))

(defmethod show ((w widget))
  (xlib:map-subwindows (context-dpy *context*) (widget-xwin w))
  (xlib:map-window (context-dpy *context*) (widget-xwin w)))

(defmethod hide ((w widget))
  (xlib:unmap-subwindows (context-dpy *context*) (widget-xwin w))
  (xlib:unmap-window (context-dpy *context*) (widget-xwin w)))

(defmethod focus ((w widget))
  (when (widget-mapped w)
    (xlib:set-input-focus (context-dpy *context*) (widget-xwin w))))

(defmethod destroy-widget ((w widget))
  (queue-destroy w))

(defmethod destroy ((w widget))
  (on-event w (make-destroy-notify-event)))

;; Binding listeners and emitting signals
(defmethod bind ((w widget) evt fun)
  (let ((ref (gensym "BIND")))
    (push (list ref fun) (gethash evt (listeners w)))
    ref))

(defmacro with-event ((widget event slots) &body body)
  ;; Transform slots' elements into the symbol-package of event
  ;; to make with-event usable both within and outside of barium.
  (let* ((evpak (symbol-package event))
         (pak-slots (mapcar #'(lambda (s)
                                (find-symbol (format nil "~s" s) evpak)) slots))
         (pairs (mapcar #'list slots pak-slots)))
    `(bind ,widget ',event
           #'(lambda (,widget ,event)
               (declare (ignorable ,widget))
               (with-slots ,pairs ,event
                 ,@body)))))

(defmacro with-signal (widget signal &body body)
  (let ((ws (if (consp widget) widget (list widget))))
    `(let ((fn #'(lambda (,(car ws))
                   (declare (ignorable ,(car ws)))
                   ,@body)))
       ,@(loop for w in ws collect `(bind ,w ,signal fn)))))

(defmethod unbind ((w widget) ref)
  (maphash #'(lambda (ev-type ev-listeners)
               (declare (ignore ev-type))
               (remove-if #'(lambda (li) (eq (car li) ref)) ev-listeners))
           (listeners w)))

(defmethod emit ((w widget) event)
  (let ((event-name (class-name (class-of event))))
    (loop for (ref fun) in (gethash event-name (listeners w)) do
      (funcall fun w event))))

(defmethod emit ((w widget) (sig symbol))
  (loop for (ref fun) in (gethash sig (listeners w)) do
    (funcall fun w)))

;; These are here to provide a fallback implementation,
;; but widgets will want to specialize on them.
(defmethod on-event ((w widget) evt))

(defmethod draw ((w widget)))

;; Events and relevant other callbacks are made available to listeners
(defmethod on-event :after ((w widget) evt)
  (emit w evt))

(defmethod draw :after ((w widget))
  (emit w :draw))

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
  (loop ;; recurse on all children
    for k being the hash-keys in *widget-table* using (hash-value v)
    do (when (eq w (widget-parent v))
         (on-event v e)))

  (xlib:unmap-subwindows (context-dpy *context*) (widget-xwin w))
  (xlib:unmap-window (context-dpy *context*) (widget-xwin w))
  (xlib:destroy-window (context-dpy *context*) (widget-xwin w))

  (unqueue-widget w)
  (remhash (widget-xwin w) *widget-table*)
  (setf (widget-xwin w) nil))

(defmethod on-event ((w widget) (e map-notify-event))
  (setf (widget-mapped w) t))

(defmethod on-event ((w widget) (e unmap-notify-event))
  (setf (widget-mapped w) nil))

(defmethod on-event ((w widget) (e exposure-event))
  (redraw w))

(defmethod make-xic ((w widget))
  (let* ((xim (context-xim *context*))
         (style '(:preedit-nothing :status-nothing))
         (xic (xlib:create-ic xim style (widget-xwin w))))
    (trivial-garbage:finalize w (lambda ()
                                  (xlib:destroy-ic xic)))
    (setf (widget-xic w) xic)))

(defun update-input-grab ()
  (let ((dpy (context-dpy *context*))
        (gw (car (context-grabstack *context*))))
    (if gw
        (let ((xwid (widget-xwin gw))
              (evtmask (cffi:foreign-bitfield-value
                        'xlib::x-event-mask-flags '(:button-press-mask
                                                    :button-release-mask))))
          (xlib:grab-pointer dpy xwid t evtmask :async :async 0 0 0)
          (xlib:grab-keyboard dpy xwid t :async :async 0))
        (progn
          (xlib:ungrab-pointer dpy 0)
          (xlib:ungrab-keyboard dpy 0)))))

(defmethod grab-input ((w widget))
  (unless (eq (car (context-grabstack *context*)) w)
    (push w (context-grabstack *context*)))
  (update-input-grab))

(defmethod ungrab-input ((w widget))
  (unless (eq (car (context-grabstack *context*)) w)
    (error "Invalid ungrab-input"))
  (pop (context-grabstack *context*))
  (update-input-grab))
