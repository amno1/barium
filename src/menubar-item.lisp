;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass menubar-item (label pointer-focus-receiver)
  ((menu :initarg :menu :initform nil)
   (sig :initarg :signal :initform nil)
   (opened :initform nil)))

(defmethod print-slots :after ((i menubar-item) stream)
  (with-slots (menu sig) i
    (format stream " MENU=~A SIG=~A"
            menu sig)))

(defun make-menubar-item (parent args)
  (apply #'make-instance 'menubar-item :parent parent args))

(defmethod initialize-instance :around
    ((i menubar-item)
     &rest args
     &key parent (background :inherit)
       (font (get-prop-value :ui.menu.font))
       (text "menubar-item") (padding 5) (x-align :center) (y-align :center)
       menu signal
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

(defmethod draw ((i menubar-item))
  (with-slots (font text padding width height x-align y-align
               has-pointer-focus opened) i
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
               (tex (cairo:text-extents cr text))
               (text-x (text-x width tex x-align padding))
               (text-y (text-y height fex tex y-align padding)))
          (cairo:move-to cr text-x text-y)
          (set-source-rgb cr (get-color i))
          (cairo:show-text cr text))))))

(defmethod focus-changed-hook ((i menubar-item))
  (with-slots (menu has-pointer-focus opened parent) i
    (when (and has-pointer-focus
               (not (null (menubar-opened parent)))
               (not (eq i (menubar-opened parent))))
      (collapse-down (menubar-opened parent))
      (when menu
        (setf opened (popup i menu :bottom)
              (menubar-opened parent) i))))
  (redraw i))

(defmethod on-event :before ((i menubar-item) (e button-press-event))
  (with-slots (menu sig opened parent) i
    (with-slots (button) e
      (when (= 1 button)
        (format t "~&Menubar item activated: ~A~%" (get-text i))
        (if menu
            (setf opened (popup i menu :bottom)
                  (menubar-opened parent) i)
            (when sig
              (emit (get-toplevel-window i) sig)))))))

(defmethod collapse-up ((i menubar-item))
  (with-slots (opened parent) i
    (setf opened nil
          (menubar-opened parent) nil))
  (redraw i))

(defmethod collapse-down ((i menubar-item))
  (with-slots (opened) i
    (when opened
      (collapse-down opened)
      (setf opened nil)))
  (redraw i))
