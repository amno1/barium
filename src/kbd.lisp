(in-package #:barium)

;; Base class for widgets that take part in the focus cycle
;; and can receive keyboard focus and process key events.
(defclass kbd-receiver ()
  ((parent :initarg :parent)
   (kbd-arbiter :initform nil)
   (kbd-focus-id :initform nil :initarg :focus-id :accessor kbd-focus-id)))

(defun get-arbiter (obj)
  (if (subtypep (type-of obj) 'kbd-arbiter)
      obj
      (get-arbiter (slot-value obj 'parent))))

(defmethod initialize-instance :after
  ((w kbd-receiver) &key parent focus-id)
  (with-slots ((arbiter kbd-arbiter)) w
    (setf arbiter (get-arbiter w))
    (kbd-arbiter-add-target arbiter w)))

(defmethod on-event :before ((w kbd-receiver) (e button-press-event))
  (kbd-arbiter-request-focus (slot-value w 'kbd-arbiter) w))

(defmethod on-event :around ((w kbd-receiver) (e key-press-event))
  (with-slots (state keysym) e
    (cond ((and (null state) (eq keysym :tab)) ;; TAB
           (kbd-arbiter-focus-next (slot-value w 'kbd-arbiter)))
          ((and (equal state '(:shift)) (eq keysym :iso-left-tab)) ;; Shift-TAB
           (kbd-arbiter-focus-prev (slot-value w 'kbd-arbiter)))
          (t
           (call-next-method)))))

;; Base class for container widgets that control the keyboard focus
;; of registered sub-widgets (keyboard receivers).
(defclass kbd-arbiter ()
  ((kbd-next-id :initform 1)
   (kbd-targets :initform nil)
   (kbd-last-focused :initform nil)))

(defun bump-next-id (arb)
  (with-slots ((next-id kbd-next-id) (targets kbd-targets)) arb
    (when (find next-id targets :key #'kbd-focus-id) ; already taken
      (setf next-id (1+ next-id))
      (bump-next-id arb))))

(defmethod kbd-arbiter-add-target ((arb kbd-arbiter) (w kbd-receiver))
  (with-slots ((next-id kbd-next-id) (targets kbd-targets)) arb
    (with-slots ((focus-id kbd-focus-id)) w
      (setf focus-id (or focus-id next-id)
            targets (cons w targets))
      (bump-next-id arb))))

(defmethod on-event :before ((arb kbd-arbiter) (e focus-in-event))
  (with-slots ((last-focused kbd-last-focused)) arb
    (if last-focused
        (focus last-focused)
        (kbd-arbiter-focus-first arb))))

(defmethod on-event :around ((arb kbd-arbiter) (e key-press-event))
  (with-slots (state keysym) e
    (cond ((and (null state) (eq keysym :tab)) ;; TAB
           (kbd-arbiter-focus-first arb))
          ((and (equal state '(:shift)) (eq keysym :iso-left-tab)) ;; Shift-TAB
           (kbd-arbiter-focus-last arb))
          (t
           (call-next-method)))))

(defun lookup-id (arb id)
  (with-slots ((targets kbd-targets)) arb
    (find id targets :key #'kbd-focus-id)))

(defun get-first-target (arb)
  (with-slots ((targets kbd-targets)) arb
    (when targets
      (lookup-id arb (apply #'min (mapcar #'kbd-focus-id targets))))))

(defun get-last-target (arb)
  (with-slots ((targets kbd-targets)) arb
    (when targets
      (lookup-id arb (apply #'max (mapcar #'kbd-focus-id targets))))))

(defun get-next-target (arb id)
  (with-slots ((targets kbd-targets)) arb
    (when targets
      (let ((ids (remove-if #'(lambda (x) (<= x id))
                            (mapcar #'kbd-focus-id targets))))
        (when ids
          (lookup-id arb (apply #'min ids)))))))

(defun get-prev-target (arb id)
  (with-slots ((targets kbd-targets)) arb
    (when targets
      (let ((ids (remove-if #'(lambda (x) (>= x id))
                            (mapcar #'kbd-focus-id targets))))
        (when ids
          (lookup-id arb (apply #'max ids)))))))

(defmethod kbd-arbiter-request-focus ((arb kbd-arbiter) (w kbd-receiver))
  (focus w)
  (setf (slot-value arb 'kbd-last-focused) w))

(defmethod kbd-arbiter-focus-first ((arb kbd-arbiter))
  (with-slots ((targets kbd-targets)) arb
    (when targets
      (kbd-arbiter-request-focus arb (get-first-target arb)))))

(defmethod kbd-arbiter-focus-last ((arb kbd-arbiter))
  (with-slots ((targets kbd-targets)) arb
    (when targets
      (kbd-arbiter-request-focus arb (get-last-target arb)))))

(defmethod kbd-arbiter-focus-next ((arb kbd-arbiter))
  (with-slots ((last-focused kbd-last-focused) (targets kbd-targets)) arb
    (when last-focused
      (let ((next-target (or (get-next-target arb (kbd-focus-id last-focused))
                             (get-first-target arb))))
        (kbd-arbiter-request-focus arb next-target)))))

(defmethod kbd-arbiter-focus-prev ((arb kbd-arbiter))
  (with-slots ((last-focused kbd-last-focused)) arb
    (when last-focused
      (let ((prev-target (or (get-prev-target arb (kbd-focus-id last-focused))
                             (get-last-target arb))))
        (kbd-arbiter-request-focus arb prev-target)))))
