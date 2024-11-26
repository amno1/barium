(in-package #:cairo)

(define-foreign-library cairo
  (t (:default "libcairo")))
(use-foreign-library cairo)

;; N.B.: Sections according to /usr/include/cairo/cairo.h

(defctype context :pointer)
(defctype surface :pointer)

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
          ,@body
       (context-destroy ,cr-sym))))

;; Modify state

(defcfun ("cairo_set_source_rgb" set-source-rgb) :void
  (cr context)
  (red :double)
  (green :double)
  (blue :double))

(defcfun ("cairo_set_source_rgba" set-source-rgba) :void
  (cr context)
  (red :double)
  (green :double)
  (blue :double)
  (alpha :double))

(defcfun ("cairo_set_line_width" set-line-width) :void
  (cr context)
  (width :double))

(defcfun ("cairo_set_dash" %set-dash) :void
  (cr context)
  (dashes (:pointer :double))
  (num-dashes :int)
  (offset :double))

(defun set-dash (cr dashes &optional (offset 0))
  (let ((count (length dashes)))
    (with-foreign-object (a :double count)
      (dotimes (i count)
        (setf (mem-aref a :double i) (coerce (nth i dashes) 'double-float)))
      (%set-dash cr a count (coerce offset 'double-float)))))

(defcfun ("cairo_scale" scale) :void
  (cr context)
  (sx :double)
  (sy :double))


;; Path creation functions

(defcfun ("cairo_move_to" move-to) :void
  (cr context)
  (x :double)
  (y :double))

(defcfun ("cairo_line_to" line-to) :void
  (cr context)
  (x :double)
  (y :double))

(defcfun ("cairo_rectangle" rectangle) :void
  (cr context)
  (x :double)
  (y :double)
  (width :double)
  (height :double))


;; Painting functions

(defcfun ("cairo_paint" paint) :void
  (cr context))

(defcfun ("cairo_paint_with_alpha" paint-with-alpha) :void
  (cr context)
  (alpha :double))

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
  (size :double))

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

(defun text-extents (cr text)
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
