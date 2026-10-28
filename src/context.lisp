;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; The props registry is a hash table of entries, stored under keys
;; that are "well known" keyword symbols e.g. :ui.widget.background.
;; The key can be used to access the value, which is a prop-entry
;; struct, with slots for the type, default value and current value.
;; Barium code uses get-prop-value to get all constants governing UI
;; look & feel; client code can also use or extend this mechanism.

;; Type is a keyword symbol and can be:
;;    :boolean
;;    :integer
;;    :float
;;    :string
;;    :color-rgb
;;    :font (make-font with :family, :size, :weight & :slant)

(defstruct prop-entry
  (type nil :type symbol)
  (default nil)
  (current nil))

;; It is envisioned that this might be read from an init file,
;; potentially augmented by client application-specific files.
(defun default-props ()
  `(;; Key                       Type              Initial/Default
    ( :ui.accelerator.color      :color-rgb        #xd80000 )
    ( :ui.button.font            :font
      ,(make-font :family "Liberation Sans" :size 20) )
    ( :ui.button.text-color      :color-rgb        #x000000 )
    ( :ui.entry.background       :color-rgb        #xffffff )
    ( :ui.entry.cursor-color     :color-rgb        #x000000 )
    ( :ui.entry.hl-active-color  :color-rgb        #xffe080 )
    ( :ui.entry.hl-inactive-color :color-rgb       #xc0c0d0 )
    ( :ui.entry.font             :font
      ,(make-font :family "Liberation Sans" :size 20) )
    ( :ui.entry.text-color       :color-rgb        #x000060 )
    ( :ui.label.font             :font
      ,(make-font :family "Liberation Sans" :size 20) )
    ( :ui.label.text-color       :color-rgb        #x000000 )
    ( :ui.listbox.text-color     :color-rgb        #x101010 )
    ( :ui.listbox.text-selected  :color-rgb        #xffffff )
    ( :ui.listbox.background     :color-rgb        #xffffff )
    ( :ui.listbox.bg-even-rows   :color-rgb        #xe5e5e5 )
    ( :ui.listbox.bg-odd-rows    :color-rgb        #xffffff )
    ( :ui.listbox.bg-selected    :color-rgb        #x0000ff )
    ( :ui.listbox.bg-inactive    :color-rgb        #x606060 )
    ( :ui.listbox.font           :font
      ,(make-font :family "Liberation Sans" :size 18) )
    ( :ui.menu.font              :font
      ,(make-font :family "Liberation Sans" :size 18) )
    ( :ui.menu.background        :color-rgb        #xf0f0f0 )
    ( :ui.menu.bg-selected       :color-rgb        #xa0c0ff )
    ( :ui.menu.hotkey.color      :color-rgb        #x004800 )
    ( :ui.menu.icon.size         :integer                24 )
    ( :ui.widget.background      :color-rgb        #xd9d9d9 )
    ))

(defun make-props ()
  (let ((props (make-hash-table)))
    (loop for (key type value) in (default-props) do
      (setf (gethash key props)
            (make-prop-entry :type type :default value :current value)))
    props))

(defun get-prop-value (key)
  (prop-entry-current (gethash key *props*)))


;; Context variables dynamically bound within `with-barium':
(defvar *dpy*)
(defvar *screen*)
(defvar *root-window*)
(defvar *xim*)
(defvar *props*)
(defvar *grabstack*)
(defvar *modal-stack*)
(defvar *last-event-time*)
(defvar *cursors*)

;; Set to t before entering with-barium to run the X connection in
;; synchronous mode, for debugging (see xlib:synchronize).
(defvar *x-synchronous* nil)

(defun display-height ()
  (xlib:display-height *dpy* *screen*))

(defun display-width ()
  (xlib:display-width *dpy* *screen*))

(defmacro with-barium (() &body body)
  `(xlib:with-current-display *dpy*
     (when *x-synchronous*
       (xlib:synchronize *dpy* t))
     (let* ((*screen* (xlib:default-screen *dpy*))
            (*root-window* (xlib:default-root-window *dpy*))
            (*xim* (xlib:open-im *dpy*))
            (*props* (make-props))
            (*grabstack* nil)
            (*modal-stack* nil)
            (*last-event-time* 0)
            (*cursors* (make-hash-table))
            (*widget-table* (make-hash-table))
            (*foreign-widget-table* (make-hash-table))
            (*selections-acquired* (make-hash-table))

            ;; FIXME: these are defvar'd in event-loop.lisp. Move them here?
            (*grid-layout-list* nil)
            (*grid-resize-list* nil)
            (*set-geometry-list* nil)
            (*set-position-list* nil)
            (*set-size-list* nil)
            (*redraw-list* nil)
            (*destroy-list* nil)
            (*map-list* nil))
       (unless (xlib:xim-has-input-style
                *xim* '(:preedit-nothing :status-nothing))
         (error "XIM: missing input style :preedit-nothing :status-nothing"))
       (multiple-value-prog1 (progn ,@body)
         (xlib:sync *dpy* nil)
         (xlib:signal-pending-x-errors)))))

(defmacro with-x-errors-ignored ((&rest codes) &body body)
  "Execute `body', ignoring X errors caused by the requests it makes. If any
`codes' (X error codes) are given, only errors with those codes are ignored."
  `(xlib:with-x-errors-ignored (*dpy* (list ,@codes))
     ,@body))
