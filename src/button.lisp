(in-package #:barium)

(defclass button (widget)
  ((parent :initarg :parent :initform nil :accessor button-parent)
   (focused :initarg :focused :initform nil :accessor button-focused)
   (label :initarg :label :initform nil :accessor button-label)))

(defmethod print-object ((b button) stream)
  (print-unreadable-object (b stream :type t)
    (with-slots (xwin x y width height parent focused label) b
      (format stream "XWIN=~A ~Ax~A at ~Ax~A PARENT=~A FOCUSED=~A LABEL=~A"
              xwin width height x y parent focused label))))

(defmethod initialize-instance :after
    ((b button)
     &key parent (x 30) (y 150) (width 120) (height 20) (text "Click me!"))

  (let* ((xwin (xlib:create-window
                :parent (widget-xwin parent)
                :x x :y y :width width :height height
                :background #x444444
                :event-mask (xlib:make-event-mask :structure-notify
                                                  :exposure
                                                  :enter-window
                                                  :leave-window
                                                  :key-press
                                                  :key-release
                                                  :button-press
                                                  :button-release))))
    (setf (widget-xwin b) xwin
          (widget-x b) x
          (widget-y b) y
          (widget-width b) width
          (widget-height b) height
          (gethash (window-id xwin) *widget-table*) b)
    (let ((label (make-instance 'label :parent b :x 1 :y 1
                                       :width (- width 2) :height (- height 2)
                                       :text text)))
      (setf (button-label b) label))))

(defmethod on-configure-notify ((b button) params)
  (format t "~&button on-configure-notify on ~A~%  ~A~%" b params)
  (dispatch-user-cb b :configure-notify params))

(defmethod on-exposure ((b button) params)
  (format t "~&button on-exposure on ~A~%  ~A~%" b params)
  (let ((gc (xlib:create-gcontext
             :drawable (context-root *context*)
             :font (xlib:font-id (context-font *context*))
             :foreground (if (button-focused b) #x4444ff #x0000cc)
             :background #x000000)))
    (xlib:draw-rectangle (widget-xwin b) gc
                         0 0 (1- (widget-width b)) (1- (widget-height b)))))

(defmethod on-enter-notify ((b button) params)
  (format t "~&button on-enter-notify on ~A~%  ~A~%" b params)
  (setf (button-focused b) t)
  (expose b))

(defmethod on-leave-notify ((b button) params)
  (format t "~&button on-leave-notify on ~A~%  ~A~%" b params)
  (setf (button-focused b) nil)
  (expose b))

;; Invoke user-bound callbacks
(defmethod on-button-press ((b button) params)
  (dispatch-user-cb b :button-press params))

(defmethod on-button-release ((b button) params)
  (dispatch-user-cb b :button-release params))

(defmethod on-key-press ((b button) params)
  (dispatch-user-cb b :key-press params))

(defmethod on-key-release ((b button) params)
  (dispatch-user-cb b :key-release params))
