(in-package #:barium)

;; API
(defgeneric show (widget))
(defgeneric hide (widget))
(defgeneric destroy (widget))
(defgeneric bind (widget signal fun &optional cb-data))
(defgeneric unbind (widget ref))

(defgeneric get-x (widget))
(defgeneric get-y (widget))
(defgeneric get-width (widget))
(defgeneric get-height (widget))
(defgeneric get-text (widget))

(defgeneric get-background (widget))
(defgeneric set-background (widget background))
(defgeneric set-color (widget color))
(defgeneric set-cursor (widget cursor foreground background))

(defgeneric move (widget x y &optional relative))
(defgeneric resize (widget width height &optional relative))
(defgeneric set-x (widget x))
(defgeneric set-y (widget y))
(defgeneric set-width (widget width))
(defgeneric set-height (widget height))
(defgeneric set-text (widget text))
(defgeneric set-font (widget font-name))

(defgeneric gl-swap-buffers (widget)) ; gl-area only
(defgeneric gl-make-current (widget)) ; gl-area only

;; callbacks
(defgeneric on-client-message (widget args))
(defgeneric on-configure-notify (widget args))
(defgeneric on-destroy-notify (widget args))
(defgeneric on-map-notify (widget args))
(defgeneric on-unmap-notify (widget args))
(defgeneric on-exposure (widget args))
(defgeneric on-enter-notify (widget args))
(defgeneric on-leave-notify (widget args))
(defgeneric on-focus-in (widget args))
(defgeneric on-focus-out (widget args))
(defgeneric on-button-press (widget args))
(defgeneric on-button-release (widget args))
(defgeneric on-key-press (widget args))
(defgeneric on-key-release (widget args))
(defgeneric on-relocate (widget x y))
(defgeneric on-resize (widget width height))
(defgeneric on-close (widget)) ; WM_DELETE on top-level window
(defgeneric draw (widget))

;; internal
(defgeneric print-slots (widget stream))
(defgeneric %destroy (widget))
(defgeneric set-geometry (widget))
(defgeneric emit (widget signal params))
(defgeneric focus (widget))
