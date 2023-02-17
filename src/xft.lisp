(in-package #:barium)

(cffi:define-foreign-library xft
  (t (:default "libXft")))
(cffi:use-foreign-library xft)

(cffi:defcfun ("XftNameUnparse" %xft-name-unparse) :bool
  (xft-pattern :pointer)
  (string-return :pointer)
  (len :int))

(cffi:defcstruct xft-font-set
  (nfont :int)
  (sfont :int)
  (fonts :pointer))

(cffi:defcfun ("XftListFonts" %xft-list-fonts) :pointer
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

(defun xft-list-fonts ()
  (let* ((dpy (context-dpy *context*))
         (dpy-ptr (xlib:display-ptr-xlib dpy))
         (screen (context-screen *context*))
         result-list)
    (cffi:with-foreign-object (xfs '(:struct xft-font-set))
      (setf xfs (%xft-list-fonts dpy-ptr screen
                                 :pointer (cffi:null-pointer)
                                 ;; FIXME constants from freetype:
                                 :string "file" :string "index"
                                 :string "foundry" :string "family"
                                 :string "slant" :string "style"
                                 :string "weight" :string "size"
                                 :string "pixelsize" :string "encoding"
                                 :string "spacing"
                                 :pointer (cffi:null-pointer)))
      (cffi:with-foreign-slots ((nfont fonts) xfs (:struct xft-font-set))
        (loop for i from 0 below nfont do
          (let* ((pattern (cffi:mem-aref fonts :pointer i))
                 (result (cffi:with-foreign-pointer-as-string (m 4096)
                           (%xft-name-unparse pattern m 4095))))
            (push (convert-font-descr result) result-list))))
      (sort result-list #'string< :key #'car))))

(defun xft-list-font-names ()
  (labels
      ((split-on-comma (str)
         (loop for start = 0 then (1+ finish)
               for finish = (position #\, str :start start)
               collecting (subseq str start finish)
               until (null finish))))
    (let ((fonts (mapcar #'car (xft-list-fonts))))
      (remove-duplicates
       (sort (mapcan #'split-on-comma fonts) #'string<)
       :test #'string=))))

(cffi:defcstruct x-glyph-info
  (width :unsigned-short)
  (height :unsigned-short)
  (x :short)
  (y :short)
  (x-off :short)
  (y-off :short))

(cffi:defcfun ("XftFontOpenName" %xft-font-open-name) :pointer
  (dpy :pointer)
  (screen :int)
  (name :string))

(defun xft-font-open-name (dpy screen name)
  (%xft-font-open-name (xlib:display-ptr-xlib dpy) screen name))

(cffi:defcfun ("XftFontOpenXlfd" %xft-font-open-xlfd) :pointer
  (dpy :pointer)
  (screen :int)
  (name :string))

(defun xft-font-open-xlfd (dpy screen name)
  (%xft-font-open-xlfd (xlib:display-ptr-xlib dpy) screen name))

;; FIXME TODO use this in a tg:finalize ?
(cffi:defcfun ("XftFontClose" %xft-font-close) :void
  (xft-font :pointer))

(cffi:defcfun ("XftTextExtentsUtf8" %xft-text-extents-utf8) :void
  (dpy :pointer)
  (xft-font :pointer)
  (string :string)
  (len :int)
  (glyph-info-return (:pointer (:struct x-glyph-info))))

(defun xft-text-extents (font string)
  (let* ((dpy (context-dpy *context*))
         (dpy-ptr (xlib:display-ptr-xlib dpy)))
    (cffi:with-foreign-object (xgi '(:struct x-glyph-info))
      (%xft-text-extents-utf8 dpy-ptr font string
                              (trivial-utf-8:utf-8-byte-length string) xgi)
      (cffi:with-foreign-slots ((width height x y x-off y-off)
                                xgi (:struct x-glyph-info))
        (list :width width :height height
              :x x :y y :x-off x-off :y-off y-off)))))


(cffi:defcfun ("XftDrawCreate" %xft-draw-create) :pointer
  (dpy :pointer)
  (drawable :unsigned-long)
  (visual :pointer)
  (colormap :unsigned-long))

(defun xft-draw-create (win)
  (let* ((dpy (context-dpy *context*))
         (dpy-ptr (xlib:display-ptr-xlib dpy))
         (screen (context-screen *context*))
         (xwid (xlib:window-id win))
         (visual (xlib::xdefault-visual dpy-ptr screen))
         (cmap (xlib::xdefault-colormap dpy-ptr screen)))
    (%xft-draw-create dpy-ptr xwid visual cmap)))

;; FIXME TODO use this in a tg:finalize ?
(cffi:defcfun ("XftDrawDestroy" %xft-draw-destroy) :void
  (xft-draw :pointer))

(cffi:defcstruct x-render-color
  (red :unsigned-short)
  (green :unsigned-short)
  (blue :unsigned-short)
  (alpha :unsigned-short))

(cffi:defcstruct xft-color
  (pixel :unsigned-long)
  (color (:struct x-render-color)))

(cffi:defcfun ("XftDrawStringUtf8" %xft-draw-string-utf8) :void
  (xft-draw :pointer)
  (xft-color (:pointer (:struct xft-color)))
  (xft-font :pointer)
  (x :int)
  (y :int)
  (string :string)
  (len :int))

(defun xft-draw-string (draw font clr x y string)
  (cffi:with-foreign-object (xc '(:struct xft-color))
    (cffi:with-foreign-slots ((pixel color) xc (:struct xft-color))
      (cffi:with-foreign-object (xrc '(:struct x-render-color))
        (cffi:with-foreign-slots ((red green blue alpha) xrc (:struct x-render-color))
          (setf red (* #x0101 (color-red clr))
                green (* #x0101 (color-green clr))
                blue (* #x0101 (color-blue clr))
                alpha #xffff))
        (setf color xrc
              pixel clr)))
    (%xft-draw-string-utf8 draw xc font x y string
                           (trivial-utf-8:utf-8-byte-length string))))

(cffi:defcfun ("XftDrawRect" %xft-draw-rect) :void
  (xft-draw :pointer)
  (xft-color (:pointer (:struct xft-color)))
  (x :int)
  (y :int)
  (width :unsigned-int)
  (height :unsigned-int))

(defun xft-draw-rect (draw clr x y width height)
  (cffi:with-foreign-object (xc '(:struct xft-color))
    (cffi:with-foreign-slots ((pixel color) xc (:struct xft-color))
      (cffi:with-foreign-object (xrc '(:struct x-render-color))
        (cffi:with-foreign-slots ((red green blue alpha) xrc (:struct x-render-color))
          (setf red (* #x0101 (color-red clr))
                green (* #x0101 (color-green clr))
                blue (* #x0101 (color-blue clr))
                alpha #xffff))
        (setf color xrc
              pixel clr)))
    (when (and (> width 0) (> height 0)) ; FIXME this should not be needed, fix grid instead!
      (%xft-draw-rect draw xc x y width height))))
