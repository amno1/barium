(in-package #:barium)

;; API
(defgeneric show (widget))
(defgeneric hide (widget))
(defgeneric destroy (widget))
(defgeneric bind (widget event-type fun))

;; callbacks
(defgeneric on-configure-notify (widget args))
(defgeneric on-exposure (widget args))
(defgeneric on-button-press (widget args))
(defgeneric on-button-release (widget args))
(defgeneric on-key-press (widget args))
(defgeneric on-key-release (widget args))

;; internal
(defgeneric dispatch-user-cb (widget event-type args))
