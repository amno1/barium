;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium.cairo)

(define-foreign-library cairo
  (:unix (:or "libcairo.so.2" "libcairo.so"))
  (t (:default "libcairo")))
(use-foreign-library cairo)

;; The cairo-double type provides automatic conversion to double-float
;; so client code won't get peppered with (coerce ... 'double-float)
(defun double-lisp-to-c (value) (coerce value 'double-float))
(defctype cairo-double (:wrapper :double :to-c double-lisp-to-c))

;; N.B.: Sections according to /usr/include/cairo/cairo.h

(defctype context :pointer)
(defctype surface :pointer)
(defctype pattern :pointer)

(defcenum (status :int)
  (:success 0)
  ;;; TODO
  )

(defcenum (format :int)
  (:invalid -1)
  (:argb32 0)
  (:rgb24 1)
  (:a8 2)
  (:a1 3)
  (:rgb16-565 4)
  (:rgb30 5))


;; Functions for manipulating state objects

(defcfun ("cairo_create" context-create) context
  (surface surface))

(defcfun ("cairo_destroy" context-destroy) :void
  (cr context))

(defmacro with-context ((cr-sym surface) &body body)
  `(let ((,cr-sym (context-create ,surface)))
     (unwind-protect
          (progn ,@body)
       (context-destroy ,cr-sym))))

;; Modify state

(defcfun ("cairo_set_source" set-source) :void
  (cr context)
  (pattern pattern))

(defcfun ("cairo_set_source_rgb" set-source-rgb) :void
  (cr context)
  (red cairo-double)
  (green cairo-double)
  (blue cairo-double))

(defcfun ("cairo_set_source_rgba" set-source-rgba) :void
  (cr context)
  (red cairo-double)
  (green cairo-double)
  (blue cairo-double)
  (alpha cairo-double))

(defcfun ("cairo_set_source_surface" set-source-surface) :void
  (cr context)
  (surface surface)
  (x cairo-double)
  (y cairo-double))

(defcenum cairo-fill-rule
  (:fill-rule-winding 0)
  (:fill-rule-even-odd 1))

(defcfun ("cairo_set_fill_rule" set-fill-rule) :void
  (cr context)
  (fill-rule cairo-fill-rule))

(defcfun ("cairo_set_line_width" set-line-width) :void
  (cr context)
  (width cairo-double))

(defcenum cairo-line-cap
  (:line-cap-butt 0)
  (:line-cap-round 1)
  (:line-cap-square 2))

(defcfun ("cairo_set_line_cap" set-line-cap) :void
  (cr context)
  (cap cairo-line-cap))

(defcenum cairo-line-join
  (:line-join-miter 0)
  (:line-join-round 1)
  (:line-join-bevel 2))

(defcfun ("cairo_set_line_join" set-line-join) :void
  (cr context)
  (join cairo-line-join))

(defcfun ("cairo_set_dash" %set-dash) :void
  (cr context)
  (dashes (:pointer :double))
  (num-dashes :int)
  (offset cairo-double))

(defun set-dash (cr dashes &optional (offset 0))
  (let ((count (length dashes)))
    (with-foreign-object (a :double count)
      (dotimes (i count)
        (setf (mem-aref a :double i) (coerce (nth i dashes) 'double-float)))
      (%set-dash cr a count offset))))

(defcfun ("cairo_set_miter_limit" set-miter-limit) :void
  (cr context)
  (limit cairo-double))

(defcfun ("cairo_scale" scale) :void
  (cr context)
  (sx cairo-double)
  (sy cairo-double))

(defcfun ("cairo_translate" translate) :void
  (cr context)
  (tx cairo-double)
  (ty cairo-double))

(defcfun ("cairo_rotate" rotate) :void
  (cr context)
  (angle cairo-double))


;; Path creation functions

(defcfun ("cairo_move_to" move-to) :void
  (cr context)
  (x cairo-double)
  (y cairo-double))

(defcfun ("cairo_line_to" line-to) :void
  (cr context)
  (x cairo-double)
  (y cairo-double))

(defcfun ("cairo_rel_move_to" rel-move-to) :void
  (cr context)
  (x cairo-double)
  (y cairo-double))

(defcfun ("cairo_rel_line_to" rel-line-to) :void
  (cr context)
  (x cairo-double)
  (y cairo-double))

(defcfun ("cairo_new_path" new-path) :void
  (cr context))

(defcfun ("cairo_new_sub_path" new-sub-path) :void
  (cr context))

(defcfun ("cairo_curve_to" curve-to) :void
  (cr context)
  (x1 cairo-double)
  (y1 cairo-double)
  (x2 cairo-double)
  (y2 cairo-double)
  (x3 cairo-double)
  (y3 cairo-double))

(defcfun ("cairo_arc" arc) :void
  (cr context)
  (xc cairo-double)
  (yc cairo-double)
  (radius cairo-double)
  (angle1 cairo-double)
  (angle2 cairo-double))

(defcfun ("cairo_arc_negative" arc-negative) :void
  (cr context)
  (xc cairo-double)
  (yc cairo-double)
  (radius cairo-double)
  (angle1 cairo-double)
  (angle2 cairo-double))

(defcfun ("cairo_rectangle" rectangle) :void
  (cr context)
  (x cairo-double)
  (y cairo-double)
  (width cairo-double)
  (height cairo-double))

(defcfun ("cairo_close_path" close-path) :void
  (cr context))


;; Painting functions

(defcfun ("cairo_paint" paint) :void
  (cr context))

(defcfun ("cairo_paint_with_alpha" paint-with-alpha) :void
  (cr context)
  (alpha cairo-double))

(defcfun ("cairo_stroke" stroke-path) :void
  (cr context))

(defcfun ("cairo_stroke_preserve" stroke-preserve) :void
  (cr context))

(defcfun ("cairo_fill" fill-path) :void
  (cr context))

(defcfun ("cairo_fill_preserve" fill-preserve) :void
  (cr context))


;; Clipping


;; Font/Text functions

(defcenum font-slant :normal :italic :oblique)
(defcenum font-weight :normal :bold)

(defcstruct %font-extents
  (ascent :double)
  (descent :double)
  (height :double)
  (max-x-advance :double)
  (max-y-advance :double))

(defstruct font-extents
  (ascent 0.0d0 :type double-float)
  (descent 0.0d0 :type double-float)
  (height 0.0d0 :type double-float)
  (max-x-advance 0.0d0 :type double-float)
  (max-y-advance 0.0d0 :type double-float))

(defcstruct %text-extents
  (x-bearing :double)
  (y-bearing :double)
  (width :double)
  (height :double)
  (x-advance :double)
  (y-advance :double))

(defstruct text-extents
  (x-bearing 0.0d0 :type double-float)
  (y-bearing 0.0d0 :type double-float)
  (width 0.0d0 :type double-float)
  (height 0.0d0 :type double-float)
  (x-advance 0.0d0 :type double-float)
  (y-advance 0.0d0 :type double-float))

(defcfun ("cairo_select_font_face" select-font-face) :void
  (cr context)
  (family :string)
  (slant font-slant)
  (weight font-weight))

(defcfun ("cairo_set_font_size" set-font-size) :void
  (cr context)
  (size cairo-double))

(defcfun ("cairo_show_text" show-text) :void
  (cr context)
  (text :string))

(defcfun ("cairo_font_extents" %font-extents) :void
  (cr context)
  (fe-return (:pointer (:struct %font-extents))))

(defun font-extents (cr)
  (with-foreign-object (fe '(:struct %font-extents))
    (%font-extents cr fe)
    (with-foreign-slots ((ascent descent height max-x-advance max-y-advance)
                         fe (:struct %font-extents))
      (make-font-extents :ascent ascent :descent descent :height height
                         :max-x-advance max-x-advance
                         :max-y-advance max-y-advance))))

(defcfun ("cairo_text_extents" %text-extents) :void
  (cr context)
  (text :string)
  (te-return (:pointer (:struct %text-extents))))

(defun text-extents-slow (cr text)
  (with-foreign-object (te '(:struct %text-extents))
    (%text-extents cr text te)
    (with-foreign-slots ((x-bearing y-bearing width height x-advance y-advance)
                         te (:struct %text-extents))
      (make-text-extents :x-bearing x-bearing :y-bearing y-bearing
                         :width width :height height
                         :x-advance x-advance :y-advance y-advance))))

(defmacro with-text-extents ((fields tex) &body body)
  (let ((pairs (mapcar
                #'list fields
                '(x-bearing y-bearing width height x-advance y-advance))))
    `(with-slots ,pairs ,tex
         ,@body)))


;; Query functions


;; Surface manipulation

(defcfun ("cairo_surface_destroy" surface-destroy) :void
  (surface surface))

(defcfun ("cairo_surface_write_to_png" surface-write-to-png) status
  (surface surface)
  (filename :string))


;; Image-surface functions

(defcfun ("cairo_image_surface_create" image-surface-create) surface
  (fmt format)
  (width :int)
  (height :int))

(defcfun ("cairo_image_surface_create_from_png" image-surface-create-from-png) surface
  (filename :string))

(defcfun ("cairo_image_surface_get_width" image-surface-get-width) :int
  (surface surface))

(defcfun ("cairo_image_surface_get_height" image-surface-get-height) :int
  (surface surface))


;; Pattern creation functions

(defcfun ("cairo_pattern_create_linear" pattern-create-linear) pattern
  (x0 cairo-double)
  (y0 cairo-double)
  (x1 cairo-double)
  (y1 cairo-double))

(defmacro with-pattern-linear ((pat-sym &rest args) &body body)
  `(let ((,pat-sym (pattern-create-linear ,@args)))
     (unwind-protect
          (progn ,@body)
       (pattern-destroy ,pat-sym))))

(defcfun ("cairo_pattern_create_radial" pattern-create-radial) pattern
  (cx0 cairo-double)
  (cy0 cairo-double)
  (radius0 cairo-double)
  (cx1 cairo-double)
  (cy1 cairo-double)
  (radius1 cairo-double))

(defmacro with-pattern-radial ((pat-sym &rest args) &body body)
  `(let ((,pat-sym (pattern-create-radial ,@args)))
     (unwind-protect
          (progn ,@body)
       (pattern-destroy ,pat-sym))))

(defcfun ("cairo_pattern_add_color_stop_rgb" pattern-add-color-stop-rgb) :void
  (pattern pattern)
  (offset cairo-double)
  (red cairo-double)
  (green cairo-double)
  (blue cairo-double))

(defcfun ("cairo_pattern_add_color_stop_rgba" pattern-add-color-stop-rgba) :void
  (pattern pattern)
  (offset cairo-double)
  (red cairo-double)
  (green cairo-double)
  (blue cairo-double)
  (alpha cairo-double))

(defcfun ("cairo_pattern_destroy" pattern-destroy) :void
  (pattern pattern))


;; XLib surface functions (cairo-xlib.h)

(defcfun ("cairo_xlib_surface_create" xlib-surface-create) surface
  (display :pointer)
  (drawable :unsigned-long)
  (visual :pointer)
  (width :int)
  (height :int))

(defcfun ("cairo_xlib_surface_set_size" xlib-surface-set-size) :void
  (surface surface)
  (width :int)
  (height :int))
