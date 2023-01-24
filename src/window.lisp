(in-package #:barium)

;; The sole purpose of this object is to have something to pass to
;; widget as :parent when creating a top-level window, so widget can
;; get the X window object via widget-xwin.
(defclass root-window ()
  ((xwin :initarg :xwin :accessor widget-xwin)))

;; Calling this 'window' results in an error:
;;   Cannot CHANGE-CLASS objects into CLASS metaobjects.
;; Why?
(defclass top-window (widget)
  ((title :initarg :title :accessor window-title)
   (grid :initform nil :accessor grid)))

(defmethod print-slots ((win top-window) stream)
  (call-next-method)
  (with-slots (title) win
    (format stream " TITLE=~S" title)))

(defmethod initialize-instance :around
    ((win top-window)
     &key x y width height (title "barium"))

  (let* ((base-width (or width 16))
         (base-height (or height 16))
         (real-x (or x (round (/ (- (context-width *context*) base-width) 2))))
         (real-y (or y (round (/ (- (context-height *context*) base-height) 2))))
         (root (make-instance 'root-window :xwin (context-root *context*))))
    (call-next-method win :parent root
                          :x real-x :y real-y
                          :base-width base-width :base-height base-height
                          :req-width width :req-height height
                          :background #xd9d9d9
                          :event-flags '(:structure-notify
                                         :exposure
                                         :enter-window
                                         :leave-window
                                         :focus-change
                                         :key-press
                                         :key-release
                                         :button-press
                                         :button-release))
    (xlib:change-property (widget-xwin win) :wm_name title :string 8
                                            :transform #'char-code)
    (setf (window-title win) title)
    (setf (grid win) (make-instance 'grid :owner win))))

(defmethod on-map-notify ((win top-window) params)
  (when (grid-widgets (grid win))
    (let* ((width (base-width (grid win)))
           (height (base-height (grid win)))
           (x (round (/ (- (context-width *context*) width) 2)))
           (y (round (/ (- (context-height *context*) height) 2))))
      (set-x win x)
      (set-y win y)
      (setf (base-width win) width
            (base-height win) height))))

;; Accept whatever position
(defmethod on-relocate ((win top-window) x y)
  (setf (req-x win) x
        (req-y win) y))

(defmethod on-resize ((win top-window) width height)
  (on-resize (grid win) width height))
