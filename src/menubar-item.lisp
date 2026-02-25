;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass menubar-item (label pointer-focus-receiver active-settable)
  ((menu :initarg :menu :initform nil)
   (sig :initarg :signal :initform nil)

   ;; Ignored, present to allow using the same list of items for menu & menubar
   (icon :initarg :icon :initform nil)

   (idx :initarg :idx :initform nil)
   (accel-key :initform nil)
   (accel-pos :initform nil)
   (show-accel :initform nil)
   (opened :initform nil)
   (focus-inhibit :initform nil :accessor menubar-item-focus-inhibit)))

(defmethod print-slots :after ((i menubar-item) stream)
  (with-slots (idx menu sig) i
    (format stream " IDX=~A MENU=~A SIG=~A"
            idx menu sig)))

(defun make-menubar-item (parent args)
  (apply #'make-instance 'menubar-item :parent parent args))

(defmethod initialize-instance :around
    ((i menubar-item)
     &rest args
     &key parent (background :inherit)
       (font (get-prop-value :ui.menu.font))
       (text "menubar-item") (padding 5) (x-align :center) (y-align :center)
       menu signal idx
       event-flags)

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
    ((m menubar-item)
     &key)
  (with-slots (text accel-key accel-pos) m
    (setf accel-pos (position #\& text)
          text (remove #\& text :count 1))
    (when accel-pos
      (setf accel-key (char-downcase (char text accel-pos)))))
  (update-base-size m)

  (let ((win (get-toplevel-window m)))
    (with-slots (show-accel) m
      (with-signal win :show-menu-accelerators
        (setf show-accel t)
        (redraw m))
      (with-signal win :hide-menu-accelerators
        (setf show-accel nil)
        (redraw m)))))

(defmethod draw ((i menubar-item))
  (with-slots (font text padding width height x-align y-align
               has-pointer-focus opened show-accel accel-pos) i
    (let* ((area-color (if (or has-pointer-focus opened)
                           (get-prop-value :ui.menu.bg-selected)
                           (widget-background i))))
      (with-cairo (cr i)
        ;; Clear background
        (set-source-rgb cr area-color)
        (cairo:paint cr)
        ;; Render text
        (select-font cr font)
        (let* ((fex (cairo:font-extents cr))
               (tex (cached-text-extents cr text))
               (text-x (text-x width tex x-align padding))
               (text-y (text-y height fex tex y-align padding)))
          (cairo:move-to cr text-x text-y)
          (set-source-rgb cr (get-color i))
          (cairo:show-text cr text)
          (when (and accel-pos show-accel)
            ;; Render accelerator mark
            (let* ((dx1 (line-width cr (subseq text 0 accel-pos)))
                   (dx2 (line-width cr (subseq text 0 (1+ accel-pos))))
                   (ty (+ text-y 2)))
              (set-source-rgb cr (get-prop-value :ui.accelerator.color))
              (cairo:set-line-width cr 1.5)
              (cairo:move-to cr (+ text-x dx1) ty)
              (cairo:line-to cr (+ text-x dx2) ty)
              (cairo:stroke-path cr))))))))

(defmethod focus-changed-hook ((i menubar-item))
  (with-slots (menu has-pointer-focus focus-inhibit opened idx parent) i
    (when (and has-pointer-focus
               (not focus-inhibit)
               (not (null (menubar-opened parent)))
               (not (eq i (menubar-opened parent))))
      (collapse-down (menubar-opened parent))
      (when menu
        (setf opened (popup i menu :bottom)
              (menubar-opened parent) i)))
    (set-focus-inhibit parent nil))
  (redraw i))

(defmethod activate ((i menubar-item))
  (with-slots (menu sig opened parent) i
    (if menu
        (progn
          (setf opened (popup i menu :bottom)
                (menubar-opened parent) i)
          (redraw i))
        (when sig
          (emit (get-toplevel-window i) sig)))))

(defmethod on-event ((i menubar-item) (e button-press-event))
  (with-slots (button) e
    (when (= 1 button)
      (activate i))))

(defmethod collapse-up ((i menubar-item))
  (with-slots (opened parent) i
    (setf opened nil
          (menubar-opened parent) nil))
  (redraw i))

(defmethod collapse-down ((i menubar-item))
  (with-slots (opened parent) i
    (when opened
      (collapse-down opened)
      (setf opened nil
            (menubar-opened parent) nil)))
  (redraw i))
