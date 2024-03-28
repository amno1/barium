(in-package #:xft)

(define-foreign-library xft
  (t (:default "libXft")))
(use-foreign-library xft)

(defcfun ("XftNameUnparse" %name-unparse) :bool
  (pattern :pointer)
  (string-return :pointer)
  (len :int))

(defcstruct xft-font-set
  (nfont :int)
  (sfont :int)
  (fonts :pointer))

(defcfun ("XftListFonts" %list-fonts) :pointer
  (dpy :pointer)
  (screen :int)
  &rest)

(defun convert-key-value (kv)
  (let* ((sep (position #\= kv))
         (key (intern (string-upcase (subseq kv 0 sep)) :keyword))
         (value-str (subseq kv (1+ sep)))
         (value (case key
                  ((:index :slant :spacing :weight) (parse-integer value-str))
                  ((:size :pixelsize) (read-from-string value-str))
                  (t (string-trim " " value-str)))))
    (list key value)))

(defun convert-font-descr (fd)
  (let* ((toks (loop for start = 0 then (1+ finish)
                     for finish = (position #\: fd :start start)
                     collecting (subseq fd start finish)
                     until (null finish)))
         (family (car toks))
         (rest-toks (cdr toks)))
    (list family (mapcan #'convert-key-value rest-toks))))

(defun list-fonts (dpy screen)
  (let* (result-list)
    (with-foreign-object (xfs '(:struct xft-font-set))
      (setf xfs (%list-fonts dpy screen
                             :pointer (null-pointer)
                             ;; FIXME constants from freetype:
                             :string "file" :string "index"
                             :string "foundry" :string "family"
                             :string "slant" :string "style"
                             :string "weight" :string "size"
                             :string "pixelsize" :string "encoding"
                             :string "spacing"
                             :pointer (null-pointer)))
      (with-foreign-slots ((nfont fonts) xfs (:struct xft-font-set))
        (loop for i from 0 below nfont do
          (let* ((pattern (mem-aref fonts :pointer i))
                 (result (with-foreign-pointer-as-string (m 4096)
                           (%name-unparse pattern m 4095))))
            (push (convert-font-descr result) result-list))))
      (sort result-list #'string< :key #'car))))

(defun list-font-names (dpy screen)
  (labels
      ((split-on-comma (str)
         (loop for start = 0 then (1+ finish)
               for finish = (position #\, str :start start)
               collecting (subseq str start finish)
               until (null finish))))
    (let ((fonts (mapcar #'car (list-fonts dpy screen))))
      (remove-duplicates
       (sort (mapcan #'split-on-comma fonts) #'string<)
       :test #'string=))))

(defcstruct x-glyph-info
  (width :unsigned-short)
  (height :unsigned-short)
  (x :short)
  (y :short)
  (x-off :short)
  (y-off :short))

(defcfun ("XftFontOpenName" font-open-name) :pointer
  (dpy :pointer)
  (screen :int)
  (name :string))

(defcfun ("XftFontOpenXlfd" font-open-xlfd) :pointer
  (dpy :pointer)
  (screen :int)
  (name :string))

(defcfun ("XftFontClose" font-close) :void
  (xft-font :pointer))

(defcfun ("XftTextExtentsUtf8" %text-extents-utf8) :void
  (dpy :pointer)
  (xft-font :pointer)
  (string :string)
  (len :int)
  (glyph-info-return (:pointer (:struct x-glyph-info))))

(defun text-extents (dpy font string)
  (with-foreign-object (xgi '(:struct x-glyph-info))
    (%text-extents-utf8 dpy font string
                        (trivial-utf-8:utf-8-byte-length string) xgi)
    (with-foreign-slots ((width height x y x-off y-off)
                         xgi (:struct x-glyph-info))
      (list :width width :height height
            :x x :y y :x-off x-off :y-off y-off))))


(defcfun ("XftDrawCreate" %draw-create) :pointer
  (dpy :pointer)
  (drawable :unsigned-long)
  (visual :pointer)
  (colormap :unsigned-long))

(defun draw-create (dpy win)
  (let* ((screen (xlib:default-screen dpy))
         (visual (xlib:default-visual dpy screen))
         (cmap (xlib:default-colormap dpy screen)))
    (%draw-create dpy win visual cmap)))

(defcfun ("XftDrawDestroy" draw-destroy) :void
  (xft-draw :pointer))

(defcstruct x-render-color
  (red :unsigned-short)
  (green :unsigned-short)
  (blue :unsigned-short)
  (alpha :unsigned-short))

(defcstruct xft-color
  (pixel :unsigned-long)
  (color (:struct x-render-color)))

(defcfun ("XftDrawStringUtf8" %draw-string-utf8) :void
  (xft-draw :pointer)
  (xft-color (:pointer (:struct xft-color)))
  (xft-font :pointer)
  (x :int)
  (y :int)
  (string :string)
  (len :int))

(defun draw-string (draw font clr x y string)
  (with-foreign-object (xc '(:struct xft-color))
    (with-foreign-slots ((pixel color) xc (:struct xft-color))
      (with-foreign-object (xrc '(:struct x-render-color))
        (with-foreign-slots ((red green blue alpha) xrc (:struct x-render-color))
          (setf red (* #x0101 (xlib:color-red clr))
                green (* #x0101 (xlib:color-green clr))
                blue (* #x0101 (xlib:color-blue clr))
                alpha #xffff))
        (setf color xrc
              pixel clr)))
    (%draw-string-utf8 draw xc font x y string
                       (trivial-utf-8:utf-8-byte-length string))))

(defcfun ("XftDrawRect" %draw-rect) :void
  (xft-draw :pointer)
  (xft-color (:pointer (:struct xft-color)))
  (x :int)
  (y :int)
  (width :unsigned-int)
  (height :unsigned-int))

(defun draw-rect (draw clr x y width height)
  (when (and (> width 0) (> height 0))
    (with-foreign-object (xc '(:struct xft-color))
      (with-foreign-slots ((pixel color) xc (:struct xft-color))
        (with-foreign-object (xrc '(:struct x-render-color))
          (with-foreign-slots ((red green blue alpha) xrc (:struct x-render-color))
            (setf red (* #x0101 (xlib:color-red clr))
                  green (* #x0101 (xlib:color-green clr))
                  blue (* #x0101 (xlib:color-blue clr))
                  alpha #xffff))
          (setf color xrc
                pixel clr)))
      (%draw-rect draw xc x y width height))))
