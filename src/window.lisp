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
  ((title :initarg :title :accessor window-title)))

(defmethod print-slots ((win top-window) stream)
  (call-next-method)
  (with-slots (title) win
    (format stream " TITLE=~S" title)))

(defmethod initialize-instance :around
    ((win top-window)
     &key x y (width 300) (height 300) (title "barium"))

  (let* ((real-x (or x (/ (- (context-width *context*) width) 2)))
         (real-y (or y (/ (- (context-height *context*) height) 2)))
         (root (make-instance 'root-window :xwin (context-root *context*))))
    (call-next-method win :parent root
                          :x real-x :y real-y :width width :height height
                          :background #x333333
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
    (setf (window-title win) title)))

(defmethod on-resize ((win top-window) width height)
  (format t "~&top-window on-resize to ~Ax~A~%" width height))
  ;; TODO invoke layout manager
