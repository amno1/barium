(in-package #:barium)

;; API
(defgeneric show (widget))
(defgeneric hide (widget))
(defgeneric destroy (widget))
(defgeneric bind (widget event-type fun))

;; callbacks
(defgeneric on-configure-notify (widget args))
(defgeneric on-exposure (widget args))
(defgeneric on-enter-notify (widget args))
(defgeneric on-leave-notify (widget args))
(defgeneric on-focus-in (widget args))
(defgeneric on-focus-out (widget args))
(defgeneric on-button-press (widget args))
(defgeneric on-button-release (widget args))
(defgeneric on-key-press (widget args))
(defgeneric on-key-release (widget args))

;; internal
(defgeneric print-slots (widget stream))
(defgeneric resize (widget width height))
(defgeneric draw (widget))
(defgeneric dispatch-user-cb (widget event-type args))
