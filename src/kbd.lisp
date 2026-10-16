;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defun get-arbiter (obj)
  (if (base:instance-of kbd-arbiter obj)
      obj
      (get-arbiter (slot-value obj 'parent))))

(defmethod resolve-modal ((obj t))
  (resolve-modal (get-arbiter obj)))

(defmacro divert-modal (w &body body)
  "Run body only if no diversion is needed to modal window; else raise modal."
  (let ((modal (gensym)))
    `(let ((,modal (resolve-modal ,w)))
       (if ,modal
           (raise ,modal t)
           (progn ,@body)))))

;; Base class for widgets that take part in the focus cycle
;; and can receive keyboard focus and process key events.
(defclass kbd-receiver ()
  ((parent :initarg :parent)
   (kbd-arbiter :initform nil)
   (kbd-focus-id :initform nil :initarg :focus-id :accessor kbd-focus-id)
   (kbd-focus-enabled :initform t :initarg :kbd-focus-enabled
                      :accessor kbd-focus-enabled)
   (has-kbd-focus :initform nil :reader has-kbd-focus)))

(defmethod initialize-instance :around
    ((w kbd-receiver)
     &rest args
     &key parent focus-id event-flags)

  (let ((evf (union event-flags '(:focus-change-mask
                                  :key-press-mask
                                  :key-release-mask
                                  :button-press-mask
                                  :button-release-mask))))

    (setf (getf args :event-flags) evf)
    (apply #'call-next-method w args)))

(defmethod initialize-instance :after
    ((w kbd-receiver) &key parent focus-id)
  (with-slots ((arbiter kbd-arbiter)) w
    (setf arbiter (get-arbiter w))
    (kbd-arbiter-add-target arbiter w)))

(defmethod resolve-modal ((w kbd-receiver))
  (with-slots (kbd-arbiter) w
    (resolve-modal kbd-arbiter)))

(defmethod on-event :around ((w kbd-receiver) (e destroy-notify-event))
  (with-slots (kbd-arbiter) w
    (kbd-arbiter-remove-target kbd-arbiter w))
  (call-next-method))

(defmethod on-event :around ((w kbd-receiver) (e button-press-event))
  (divert-modal w
    (with-slots (kbd-arbiter kbd-focus-enabled) w
      (when (and (get-active w) kbd-focus-enabled)
        (when (kbd-arbiter-request-focus kbd-arbiter w)
          (when (next-method-p)
            (call-next-method)))))))

(defmethod on-event :around ((w kbd-receiver) (e key-press-event))
  (with-slots (state keysym) e
    (cond ((and (null state) (eq keysym :tab)) ;; TAB & Shift-TAB - cycle focus
           (when (focus-leave-hook w)
             (kbd-arbiter-focus-next (slot-value w 'kbd-arbiter))))
          ((and (equal state '(:shift)) (eq keysym :iso-left-tab))
           (when (focus-leave-hook w)
             (kbd-arbiter-focus-prev (slot-value w 'kbd-arbiter))))
          (t
           (unless (call-next-method)
             ;; if widget's own handler did not claim it - dispatch event
             (dispatch-key (slot-value w 'kbd-arbiter) e))))))

(defmethod on-event :around ((w kbd-receiver) (e key-release-event))
  (with-slots (state keysym) e
    (cond ((and (null state) (eq keysym :tab))) ;; TAB & Shift-TAB - no-ops
          ((and (equal state '(:shift)) (eq keysym :iso-left-tab)))
          (t
           (unless (call-next-method)
             ;; if widget's own handler did not claim it - dispatch event
             (dispatch-key (slot-value w 'kbd-arbiter) e))))))

(defmethod on-event :before ((w kbd-receiver) (e focus-in-event))
  (divert-modal w
    (with-slots (kbd-arbiter kbd-focus-enabled has-kbd-focus) w
      (if (and (get-active w) kbd-focus-enabled)
          (progn
            (setf has-kbd-focus t)
            (focus-changed-hook w))
          (focus kbd-arbiter)))))

(defmethod on-event :before ((w kbd-receiver) (e focus-out-event))
  (with-slots (has-kbd-focus) w
    (setf has-kbd-focus nil))
  (focus-changed-hook w))

(defmethod focus-changed-hook ((w kbd-receiver))
  "Called both on acquiring and losing focus. Widgets will normally
want to redraw themselves on such occasions."
  )

(defmethod focus-leave-hook ((w kbd-receiver))
  "Override this method to signal whether focus can be taken away. Return nil
in case focus must remain on the widget. For example, an entry failing input
validation may want to force the user to stay there and continue editing."
  t)

(defmethod set-focus-enabled ((w kbd-receiver) value)
  (setf (kbd-focus-enabled w) value))

(defmethod (setf kbd-focus-enabled) (new-value (w kbd-receiver))
  (with-slots (kbd-arbiter kbd-focus-enabled has-kbd-focus) w
    (setf kbd-focus-enabled new-value)
    (when (and has-kbd-focus (not new-value))
      (kbd-arbiter-focus-next kbd-arbiter))))


;; Base class for container widgets that control the keyboard focus
;; of registered sub-widgets (keyboard receivers).
(defclass kbd-arbiter ()
  ((kbd-next-id :initform 1)
   (kbd-targets :initform nil)
   (kbd-last-focused :initform nil)
   (kbd-registered-keys :initform (make-hash-table :test #'equal))))

(defun bump-next-id (arb)
  (with-slots ((next-id kbd-next-id) (targets kbd-targets)) arb
    (when (find next-id targets :key #'kbd-focus-id) ; already taken
      (setf next-id (1+ next-id))
      (bump-next-id arb))))

(defmethod kbd-arbiter-add-target ((arb kbd-arbiter) (w kbd-receiver))
  (with-slots ((next-id kbd-next-id) (targets kbd-targets)) arb
    (with-slots (kbd-focus-id) w
      (setf kbd-focus-id (or kbd-focus-id next-id)
            targets (cons w targets))
      (bump-next-id arb))))

(defmethod kbd-arbiter-remove-target ((arb kbd-arbiter) (w kbd-receiver))
  (with-slots (kbd-targets kbd-last-focused) arb
    (setf kbd-targets (delete w kbd-targets))
    (when (eq kbd-last-focused w)
      ;; N.B.: do not ask the widget being removed whether it is
      ;; willing to give up focus (via focus-leave-hook).
      (let ((target (or (get-next-target arb (kbd-focus-id w))
                        (get-first-target arb))))
        (setf kbd-last-focused nil)
        (kbd-arbiter-request-focus arb target)))))

(defmethod focus ((arb kbd-arbiter))
  (divert-modal arb
    (with-slots ((last-focused kbd-last-focused)) arb
      (if last-focused
          (focus-recklessly last-focused)
          (kbd-arbiter-focus-first arb)))))

(defmethod on-event :before ((arb kbd-arbiter) (e focus-in-event))
  (divert-modal arb
    (with-slots (detail) e
      (unless (or (eq detail :notify-virtual)
                  (eq detail :notify-nonlinear-virtual))
        (focus arb)))))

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

(defmethod get-target-ids ((arb kbd-arbiter))
  (with-slots ((targets kbd-targets)) arb
    (mapcar #'kbd-focus-id
            (remove-if-not #'(lambda (w) (and (widget-mapped w)
                                              (kbd-focus-enabled w)
                                              (get-active w)))
                           targets))))

(defun get-first-target (arb)
  (let ((ids (get-target-ids arb)))
    (when ids
      (lookup-id arb (apply #'min ids)))))

(defun get-last-target (arb)
  (let ((ids (get-target-ids arb)))
    (when ids
      (lookup-id arb (apply #'max ids)))))

(defun get-next-target (arb id)
  (let ((ids (remove-if #'(lambda (x) (<= x id)) (get-target-ids arb))))
    (when ids
      (lookup-id arb (apply #'min ids)))))

(defun get-prev-target (arb id)
  (let ((ids (remove-if #'(lambda (x) (>= x id)) (get-target-ids arb))))
    (when ids
      (lookup-id arb (apply #'max ids)))))

(defmethod kbd-arbiter-request-focus ((arb kbd-arbiter) (w (eql nil)))
  ;; No-op. N.B.: this may get invoked when widgets are being removed.
  )

(defmethod kbd-arbiter-request-focus ((arb kbd-arbiter) (w kbd-receiver))
  (with-slots ((last-focused kbd-last-focused)) arb
    (when (or (null last-focused)
              (eq w last-focused)
              (focus-leave-hook last-focused))
      (focus w)
      (setf last-focused w)
      t)))

(defmethod kbd-arbiter-focus-first ((arb kbd-arbiter))
  (with-slots ((targets kbd-targets)) arb
    (let ((first-target (get-first-target arb)))
      (when first-target
        (kbd-arbiter-request-focus arb first-target)))))

(defmethod kbd-arbiter-focus-last ((arb kbd-arbiter))
  (with-slots ((targets kbd-targets)) arb
    (when targets
      (kbd-arbiter-request-focus arb (get-last-target arb)))))

(defmethod kbd-arbiter-focus-next ((arb kbd-arbiter))
  (with-slots ((last-focused kbd-last-focused) (targets kbd-targets)) arb
    (when last-focused
      (let ((target (or (get-next-target arb (kbd-focus-id last-focused))
                        (get-first-target arb))))
        (kbd-arbiter-request-focus arb target)))))

(defmethod kbd-arbiter-focus-prev ((arb kbd-arbiter))
  (with-slots ((last-focused kbd-last-focused)) arb
    (when last-focused
      (let ((target (or (get-prev-target arb (kbd-focus-id last-focused))
                        (get-last-target arb))))
        (kbd-arbiter-request-focus arb target)))))

;; key-spec, ex.: '(:control :alt :x)
;; N.B. capitals: '(:shift :control :capital-x)
(defmethod register-key ((arb kbd-arbiter) key-spec fun)
  (with-slots ((regs kbd-registered-keys)) arb
    (push fun (gethash key-spec regs))))

(defmacro with-registered-key (arb key-spec key &body body)
    `(register-key ,arb ,key-spec
                   #'(lambda (,key)
                       (declare (ignorable ,key))
                       ,@body)))

(defmethod dispatch-key ((arb kbd-arbiter) (e key-press-event))
  (with-slots (state keysym) e
    (when (and (null state) (or (eq keysym :alt-l) (eq keysym :alt-r)))
      (emit arb :show-menu-accelerators)
      (return-from dispatch-key t))

    (emit arb :hide-menu-accelerators)
    (with-slots ((regs kbd-registered-keys)) arb
      (let* ((spec-key (append state (list keysym)))
             (funs (gethash spec-key regs)))
        (cond
          ((or (equal spec-key '(:alt-l))
               (equal spec-key '(:alt-r)))
           (return-from dispatch-key t))
          (funs
           (loop for fun in funs do
             (funcall fun spec-key))
           t))))))

(defmethod dispatch-key ((arb kbd-arbiter) (e key-release-event))
  (with-slots (state keysym) e
    (when (and (equal state '(:alt))
               (or (eq keysym :alt-l) (eq keysym :alt-r)))
      (emit arb :hide-menu-accelerators)
      t)))
