;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium.glx)

(define-foreign-library opengl
  (:darwin (:framework "OpenGL"))
  (:windows "opengl32.dll" :convention :stdcall)
  (:unix (:or "libGL.so.4" "libGL.so.3" "libGL.so.2" "libGL.so.1" "libGL.so"))
  (t (:default "libGL")))
(use-foreign-library opengl)

(defcenum (glx-attributes :int)
  (:use-gl 1)
  (:buffer-size)
  (:level)
  (:rgba)
  (:double-buffer)
  (:stereo )
  (:aux-buffers)
  (:red-size)
  (:green-size)
  (:blue-size)
  (:alpha-size)
  (:depth-size)
  (:stencil-size)
  (:accum-red-size)
  (:accum-green-size)
  (:accum-blue-size)
  (:accum-alpha-size)
  (:render-type #x8011)
  (:sample-buffers 100000)
  (:samples 100001)
  (:drawable-type #x8010)
  (:dont-care -1))

(defcfun ("glXChooseVisual" %choose-visual) (:pointer (:struct visual-info))
  (display-ptr :pointer)
  (screen :int)
  (attribs :pointer))

(defun choose-visual (dpy screen attribs)
  ;; remove value for boolean attributes
  (let ((filtered-attribs '()))
    (loop for attr in attribs by #'cddr
          for value in (cdr attribs) by #'cddr
          do (cond ((eq value t) (push attr filtered-attribs))
                   ((eq value nil) t)
                   (t (push value filtered-attribs)
                      (push attr filtered-attribs))))
    (setf attribs filtered-attribs))
  ;; create the foreign attribs list
  (with-foreign-object (atts :int (1+ (length attribs)))
    (loop for i below (length attribs)
          for attr = (nth i attribs)
          do (setf (mem-aref atts :int i)
                   (typecase attr
                     (keyword (foreign-enum-value 'glx-attributes attr))
                     (t attr))))
    (setf (mem-aref atts :int (length attribs)) 0)
    (let ((vis (%choose-visual dpy screen atts)))
      (when (null-pointer-p vis)
        (error "Unable to create visual info"))
      vis)))

(defctype glx-context :pointer)

(defcfun ("glXCreateContext" %create-context) glx-context
  (display-ptr :pointer)
  (visual-infos :pointer)
  (share-list glx-context)
  (redirect :boolean))

(defun create-context (dpy visual)
  (let ((ctx (%create-context dpy visual (null-pointer) t)))
    (when (null-pointer-p ctx)
      (error "Unable to create context"))
    ctx))

(defcfun ("glXMakeCurrent" make-current) :boolean
  (display-ptr :pointer)
  (drawable drawable)
  (context glx-context))

(defcfun ("glXSwapBuffers" swap-buffers) :void
  (display-ptr :pointer)
  (drawable drawable))

(defun release-context (dpy)
  (make-current dpy 0 (null-pointer)))

(defcfun ("glXDestroyContext" destroy-context) :void
  (display-ptr :pointer)
  (context glx-context))
