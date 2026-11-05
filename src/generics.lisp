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

(defgeneric redraw (widget))

;; Events
(defgeneric bind (widget ev-type fun))
(defgeneric unbind (widget ref))

;; Callbacks
(defgeneric on-event (widget event))
(defgeneric draw (widget))
(defgeneric destroy (widget))

;; X11 events
(defstruct client-message-event msgtype format data)
(defstruct property-notify-event win atom state)
(defstruct selection-clear-event selection)
(defstruct selection-notify-event selection target property)
(defstruct selection-request-event requestor selection target property)
(defstruct configure-notify-event x y width height)
(defstruct destroy-notify-event)
(defstruct map-notify-event override-redirect)
(defstruct unmap-notify-event)
(defstruct exposure-event x y width height count)
(defstruct enter-notify-event mode full-state state x y)
(defstruct leave-notify-event mode full-state state x y)
(defstruct focus-in-event mode detail)
(defstruct focus-out-event mode detail)
(defstruct button-press-event full-state state button x y double)
(defstruct button-release-event full-state state button x y double)
(defstruct motion-notify-event full-state state button x y)
;; The value returned from handlers of the following events is significant:
;; t if event wan handled; nil for event to be dispatched further.
(defstruct key-press-event full-state state keycode keysym text x y)
(defstruct key-release-event full-state state keycode keysym text x y)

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
