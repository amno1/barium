;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass menu-item (label pointer-focus-receiver)
  ;; Configuration
  ((menu :initarg :menu :initform nil :documentation
         "Cascading submenu opened by this item, or nil")
   (sig :initarg :signal :initform nil :documentation
        "Signal to emit on the toplevel window when this item is selected")
   (icon :initarg :icon :initform nil :documentation
         "Icon to display in front of this item, or nil")
   (hotkey :initarg :hotkey :initform nil :documentation
           "Hotkey for this item (display only), or nil")
   (tick-fn :initarg :tick-fn :initform nil
            :documentation
            "Closure to evaluate when building the menu, or nil.
If `tick-fn' is non-null and evaluates to t, this item will have
a tick displayed in front of it. The closure is evaluated each
time the menu is opened.")

   ;;; State
   ;; Index of this item in the list of items
   (idx :initarg :idx :initform nil)
   ;; Accelerator key, if any, or nil
   (accel-key :initform nil)
   ;; Position of accelerator key in text, or nil
   (accel-pos :initform nil)
   ;; boolean showing whether item is currently active (selected)
   (selected :initform nil)
   ;; Currently open sub-menu for this item, or nil
   (opened :initform nil)))

(defmethod print-slots :after ((i menu-item) stream)
  (with-slots (menu sig icon hotkey tick-fn) i
    (format stream " MENU=~A SIG=~A ICON=~A HOTKEY=~A TICK-FN=~A"
            menu sig icon hotkey tick-fn)))

(defun make-menu-item (parent args)
  (apply #'make-instance 'menu-item :parent parent args))

(defmethod initialize-instance :around
    ((i menu-item)
     &rest args
     &key parent (background :inherit)
       (font (get-prop-value :ui.menu.font))
       (text "menu-item") (padding 3) (x-align :left) (y-align :center)
       idx event-flags)

  (let ((evf (union event-flags '(:button-press-mask
                                  :button-release-mask))))

    (setf (getf args :font) font
          (getf args :text) text
          (getf args :padding) padding
          (getf args :x-align) x-align
          (getf args :y-align) y-align
          (getf args :background) (resolve-background background parent)
          (getf args :event-flags) evf)
    (apply #'call-next-method i args)))

(defmethod initialize-instance :after
    ((m menu-item)
     &key)
  (with-slots (text accel-key accel-pos) m
    (setf accel-pos (position #\& text)
          text (remove #\& text :count 1))
    (when accel-pos
      (setf accel-key (char-downcase (char text accel-pos)))))
  (update-base-size m))

(defmethod set-selected ((i menu-item) value)
  (with-slots (selected) i
    (setf selected value))
  (redraw i))

(defmethod draw ((i menu-item))
  (with-slots (font text padding width height x-align y-align selected
               accel-pos) i
    (let* ((area-color (if selected
                           (get-prop-value :ui.menu.bg-selected)
                           (widget-background i))))
      (with-cairo (cr i)
        ;; Clear background
        (set-source-rgb cr area-color)
        (cairo:paint cr)
        ;; Render text
        (select-font cr font)
        (let* ((fex (cairo:font-extents cr))
               (tex (cairo:text-extents cr text))
               (text-x (text-x width tex x-align padding))
               (text-y (text-y height fex tex y-align padding)))
          (cairo:move-to cr text-x text-y)
          (set-source-rgb cr (get-color i))
          (cairo:show-text cr text)
          (when accel-pos
            ;; Render accelerator mark
            (let* ((dx1 (line-width cr (subseq text 0 accel-pos)))
                   (dx2 (line-width cr (subseq text 0 (1+ accel-pos))))
                   (ty (+ text-y 2)))
              (set-source-rgb cr (get-prop-value :ui.accelerator.color))
              (cairo:set-line-width cr 1.5)
              (cairo:move-to cr (+ text-x dx1) ty)
              (cairo:line-to cr (+ text-x dx2) ty)
              (cairo:stroke-path cr))))))))

(defmethod focus-changed-hook ((i menu-item))
  (with-slots (menu has-pointer-focus opened idx parent) i
    (when has-pointer-focus
      (setf (menu-sel-idx parent) idx))
    (when (and has-pointer-focus
               (not (null (menu-opened parent)))
               (not (eq i (menu-opened parent))))
      (collapse-down (menu-opened parent))
      (when menu
        (setf opened (popup i menu :right)
              (menu-opened parent) i))))
  (redraw i))

(defmethod activate ((i menu-item))
  (with-slots (menu sig opened idx parent) i
    (if menu
        (setf opened (popup i menu :right)
              (menu-opened parent) i)
        (progn
          (collapse-up i)
          (when sig
            (emit (get-toplevel-window i) sig))))))

(defmethod on-event :before ((i menu-item) (e button-press-event))
  (with-slots (button) e
    (when (= 1 button)
      (activate i))))

(defmethod collapse-up ((i menu-item))
  (with-slots (parent opened) i
    (collapse-up parent)
    (setf opened nil))
  (redraw i))

(defmethod collapse-down ((i menu-item))
  (with-slots (opened) i
    (when opened
      (collapse-down opened)
      (setf opened nil)))
  (redraw i))
