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
    ( :ui.entry.font             :font
      ,(make-font :family "Liberation Sans" :size 20) )
    ( :ui.entry.text-color       :color-rgb        #x000060 )
    ( :ui.label.font             :font
      ,(make-font :family "Liberation Sans" :size 20) )
    ( :ui.label.text-color       :color-rgb        #x000000 )
    ( :ui.listbox.text-color     :color-rgb        #x000000 )
    ( :ui.listbox.text-selected  :color-rgb        #xffffff )
    ( :ui.listbox.background     :color-rgb        #xffffff )
    ( :ui.listbox.bg-even-rows   :color-rgb        #xe5e5e5 )
    ( :ui.listbox.bg-odd-rows    :color-rgb        #xffffff )
    ( :ui.listbox.bg-selected    :color-rgb        #x0000ff )
    ( :ui.listbox.bg-inactive    :color-rgb        #x606060 )
    ( :ui.listbox.font           :font
      ,(make-font :family "Liberation Sans" :size 18) )
    ( :ui.listbox.text-color     :color-rgb        #x101010 )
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
  (prop-entry-current (gethash key (context-props *context*))))


(defvar *context* nil)

(defclass context ()
  ((display :initarg :display :accessor context-display)
   (dpy :initarg :dpy :accessor context-dpy)
   (screen :initarg :screen :accessor context-screen)
   (scr :initarg :scr :accessor context-scr)
   (root :initarg :root :accessor context-root)
   (width :initarg :width :accessor context-width)
   (height :initarg :height :accessor context-height)
   (xim :initarg :xim :accessor context-xim)
   (props :initform (make-props) :accessor context-props)
   (grabstack :initform nil :accessor context-grabstack)
   (last-event-time :initform 0 :accessor context-last-event-time)))

(defmethod print-object ((ctx context) stream)
  (print-unreadable-object (ctx stream :type t)
    (with-slots (display dpy screen scr width height root) ctx
      (format stream "DPY:~S=~A SCR:~A=~A ~Ax~A ROOT=~A"
              display dpy screen scr width height root))))

(defmacro with-objects (let-pairs obj-pairs &body body)
  `(let* (,@let-pairs
          ,@(loop for (var . (class . args)) in obj-pairs
                  collect `(,var (make-instance ',class ,@args))))
     ,@body))

(defmacro with-barium (() &body body)
  `(xlib:with-current-display dpy
     (let* ((screen (xlib:default-screen dpy))
            (root (xlib:default-root-window dpy))
            (width (xlib:display-width dpy screen))
            (height (xlib:display-height dpy screen))
            (xim (xlib:open-im dpy))
            (*widget-table* (make-hash-table))
            (*context* (make-instance 'context
                                      :display nil
                                      :dpy dpy
                                      :screen screen
                                      :scr nil
                                      :root root
                                      :width width
                                      :height height
                                      :xim xim))
            ;; FIXME: these are defvar'd in event-loop.
            ;; Perhaps they should be part of the context?
            (*refresh-list* nil)
            (*grid-layout-list* nil)
            (*grid-resize-list* nil)
            (*set-geometry-list* nil)
            (*redraw-list* nil)
            (*destroy-list* nil))
       (unless (xlib:xim-has-input-style
                xim '(:preedit-nothing :status-nothing))
         (error "XIM: missing input style :preedit-nothing :status-nothing"))
       ,@body)))
