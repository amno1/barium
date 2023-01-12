(in-package #:barium)

;; Calling this 'window' results in an error:
;;   Cannot CHANGE-CLASS objects into CLASS metaobjects.
;; Why?
(defclass top-window (widget)
  ((x :initarg :x :initform nil :accessor window-x)
   (y :initarg :y :initform nil :accessor window-y)
   (width :initarg :width :initform nil :accessor window-width)
   (height :initarg :height :initform nil :accessor window-height)
   (title :initarg :title :initform "barium" :accessor window-title)))

(defmethod print-object ((win top-window) stream)
  (print-unreadable-object (win stream :type t)
    (with-slots (xwin x y width height title) win
      (format stream "XWIN=~A ~Ax~A at ~Ax~A TITLE=~S"
              xwin width height x y title))))

(defmethod initialize-instance :after
    ((win top-window)
     &key x y (width 300) (height 300) (title "barium"))

  (let* ((real-x (or x (/ (- (context-width *context*) width) 2)))
         (real-y (or y (/ (- (context-height *context*) height) 2)))
         (xwin (xlib:create-window
                :parent (context-root *context*)
                :x real-x :y real-y :width width :height height
                :background #x333333
                :event-mask (xlib:make-event-mask :structure-notify
                                                  :exposure
                                                  :key-press
                                                  :key-release
                                                  :button-press
                                                  :button-release))))
    (xlib:change-property xwin :wm_name title :string 8 :transform #'char-code)
    (setf (widget-xwin win) xwin
          (window-x win) real-x
          (window-y win) real-y
          (window-width win) width
          (window-height win) height
          (gethash (window-id xwin) *widget-table*) win)))

(defmethod on-configure-notify ((win top-window) params)
  (format t "~&window-specific on-configure-notify on ~A (~A)~%" win params)
  ;; TODO update fields to reflect the size
  ;; invoke layout manager
  ;; etc.
  (dispatch-user-cb win :configure-notify params))
