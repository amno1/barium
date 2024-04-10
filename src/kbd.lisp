(in-package #:barium)

;; Base class for widgets that take part in the focus cycle
;; and can receive keyboard focus and process key events.
(defclass kbd-receiver ()
  ((parent :initarg :parent)
   (kbd-focus-id :initform nil :initarg :focus-id :accessor kbd-focus-id)))

(defmethod initialize-instance :after
  ((w kbd-receiver) &key parent focus-id)
  (kbd-arbiter-add-target parent w))

(defmethod on-event :before ((w kbd-receiver) (e button-press-event))
  (kbd-arbiter-request-focus (slot-value w 'parent) w))

(defmethod on-event :around ((w kbd-receiver) (e key-press-event))
  (with-slots (state keysym) e
    (cond ((and (= state 0) (eq keysym :tab)) ;; TAB
           (kbd-arbiter-focus-next (slot-value w 'parent)))
          ((and (= state 1) (eq keysym :iso-left-tab)) ;; Shift-TAB
           (kbd-arbiter-focus-prev (slot-value w 'parent)))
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
    (when last-focused
      (focus last-focused))))

(defmethod on-event :around ((arb kbd-arbiter) (e key-press-event))
  (with-slots (state keysym) e
    (cond ((and (= state 0) (eq keysym :tab)) ;; TAB
           (kbd-arbiter-focus-first arb))
          ((and (= state 1) (eq keysym :iso-left-tab)) ;; Shift-TAB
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
        (if ids
            (lookup-id arb (apply #'min ids))
            (get-first-target arb))))))

(defun get-prev-target (arb id)
  (with-slots ((targets kbd-targets)) arb
    (when targets
      (let ((ids (remove-if #'(lambda (x) (>= x id))
                            (mapcar #'kbd-focus-id targets))))
        (if ids
            (lookup-id arb (apply #'max ids))
            (get-last-target arb))))))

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
  (with-slots ((last-focused kbd-last-focused)) arb
    (when last-focused
      (kbd-arbiter-request-focus
       arb (get-next-target arb (kbd-focus-id last-focused))))))

(defmethod kbd-arbiter-focus-prev ((arb kbd-arbiter))
  (with-slots ((last-focused kbd-last-focused)) arb
    (when last-focused
      (kbd-arbiter-request-focus
       arb (get-prev-target arb (kbd-focus-id last-focused))))))
