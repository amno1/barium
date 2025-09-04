;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; API
(defgeneric show (widget))
(defgeneric hide (widget))

(defgeneric get-x (widget))
(defgeneric get-y (widget))
(defgeneric get-width (widget))
(defgeneric get-height (widget))
(defgeneric get-text (widget))

(defgeneric get-background (widget))
(defgeneric set-background (widget background))
(defgeneric set-color (widget color))
(defgeneric set-cursor (widget x-cursor-shape))

(defgeneric move (widget x y &optional relative))
(defgeneric resize (widget width height &optional relative))
(defgeneric set-x (widget x))
(defgeneric set-y (widget y))
(defgeneric set-width (widget width))
(defgeneric set-height (widget height))
(defgeneric set-text (widget text))
(defgeneric set-font (widget font-name))

(defgeneric close-window (widget)) ; top-level window only
(defgeneric destroy-widget (widget))

(defgeneric gl-swap-buffers (widget)) ; gl-area only
(defgeneric gl-make-current (widget)) ; gl-area only

(defgeneric refresh-enable (widget))  ; refresher derivatives
(defgeneric refresh-disable (widget)) ; refresher derivatives

(defgeneric redraw (widget))

;; Events
(defgeneric bind (widget ev-type fun))
(defgeneric unbind (widget ref))

;; Callbacks
(defgeneric on-event (widget event))
(defgeneric draw (widget))
(defgeneric refresh (widget)) ; refresher derivatives
(defgeneric destroy (widget))

;; X11 events
(defstruct client-message-event msgtype format data)
(defstruct configure-notify-event x y width height)
(defstruct destroy-notify-event)
(defstruct map-notify-event override-redirect)
(defstruct unmap-notify-event)
(defstruct exposure-event x y width height count)
(defstruct enter-notify-event mode state x y)
(defstruct leave-notify-event mode state x y)
(defstruct focus-in-event mode detail)
(defstruct focus-out-event mode detail)
(defstruct button-press-event state button x y double)
(defstruct button-release-event state button x y double)
(defstruct motion-notify-event state button x y)
;; The value returned from handlers of the following events is significant:
;; t if event wan handled; nil for event to be dispatched further.
(defstruct key-press-event state keycode keysym text x y)
(defstruct key-release-event state keycode keysym text x y)

;; Derived or synthesized events
(defstruct relocate-event x y)
(defstruct resize-event width height)
(defstruct close-event) ; WM_DELETE on top-level window

;; Internals
(defgeneric print-slots (widget stream))
(defgeneric set-geometry (widget))
(defgeneric set-position (widget))
(defgeneric set-size (widget))
(defgeneric emit (widget event))
(defgeneric focus (widget))
