;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Helper macros/functions

(defmacro instance-of (class instance)
  "Return T iff `instance' is a (direct or derived) instance of `class'"
  `(subtypep (type-of ,instance) ',class))

(defmacro reader-fn (var)
  `(lambda () ,var))

(defmacro with-multi-accessors (entries &body body)
  (if entries
      (destructuring-bind (var accessor instance) (car entries)
        `(with-accessors (,(list var accessor)) ,instance
           (with-multi-accessors ,(cdr entries) ,@body)))
      `(progn ,@body)))

(defun count-evt (tab evt)
  (let ((cnt (or (gethash evt tab) 0)))
    (setf (gethash evt tab) (1+ cnt))))

(defun print-hash-table (tab &optional (stream t))
  (loop
    for k being the hash-keys in tab using (hash-value v)
    do (format stream "~&~A -> ~A~%" k v)))

(defun strtok (str delim)
  (loop for start = 0 then (1+ finish)
        for finish = (position delim str :start start)
        collecting (subseq str start finish)
        until (null finish)))

(defun strjoin (tokens delim)
  (let ((fmt (format nil "~~{~~A~~^~A~~}" delim)))
    (format nil fmt tokens)))

(defmacro clamp (minimum value maximum)
  "Clamp value to range between minimum and maximum"
  `(max ,minimum (min ,value ,maximum)))

(defun remove-indices (list indices)
  "Return a copy of list with only those items whose zero-based indices
are not present in the list of indices."
  (loop for item in list
        for i = 0 then (1+ i)
        unless (member i indices) collect item))

(defun remove-nth (n list)
  (nconc (subseq list 0 n) (nthcdr (1+ n) list)))

(defun insert-nth (item n list)
  (nconc (subseq list 0 n) (cons item (nthcdr n list))))

;; key-spec, ex.: '(:control :alt :x)
;; N.B. capitals: '(:shift :control :capital-x)
(defun keyspec-to-str (ks)
  "Convert a key-spec list to human readable form."
  (strjoin
   (mapcar
    #'(lambda (sym)
        (case sym
          (:shift "S")
          (:control "C")
          (:alt "A")
          (t (let* ((s1 (format nil "~A" sym))
                    (s2 (if (equal (search "CAPITAL-" s1) 0)
                            (subseq s1 8)
                            s1)))
               (if (< (length s2) 2)
                   (string-downcase s2)
                   (string-capitalize s2))))))
    ks)
   "-"))


;; Pathname utilities

(defun parent-dir (path)
  "Return the parent directory of `path', an absolute-path pathname,
in the same format. The parent of the root directory `/' is itself."
 (let ((pndir (reverse (pathname-directory path))))
   (namestring
    (if (equal pndir '(:absolute))
        (make-pathname :directory pndir)
        (make-pathname :directory (reverse (cdr pndir)))))))

(defun expand-dir (path)
  "Convert the pathname `path' to the equivalent absolute-path.
The input path may be one of several formats:
- an absolute path (starting with a slash);
- an absolute path anchored at a user's home (starting with ~username/);
- an absolute path anchored at the current user's home (starting with ~/);
- a relative path.
In all cases, the corresponding absolute-path pathname object is returned."
  (labels ((expand (dir rest)
             (concatenate
              'list
              (pathname-directory
               (com.gigamonkeys.pathnames:pathname-as-directory dir))
              rest)))
    (let* ((pd (pathname-directory path))
           (dir (cond
                  ((null pd)
                   (expand (posix:getenv "PWD") nil))
                  ((eq :relative (car pd))
                   (expand (posix:getenv "PWD") (cdr pd)))
                  ((and (eq :absolute (car pd)) (eq :home (cadr pd)))
                   (expand (posix:getenv "HOME") (cddr pd)))
                  ((and (eq :absolute (car pd)) (consp (cadr pd))
                        (eq :home (caadr pd)))
                   (expand
                    ;; FIXME take this from /etc/passwd?
                    (pathname (format nil "/home/~A/" (cadadr pd)))
                    (cddr pd)))
                  ((eq :absolute (car pd))
                   ;; Do nothing - it's already an absolute path!
                   pd)
                  (t (error "Unrecognized path: ~S" path)))))
      (make-pathname :directory dir :defaults path))))

(defun directory-p (path)
  "Return T if path is a namestring corresponding to a directory."
  (equal (file-namestring path) ""))

(defun pathname-get-last (path)
  "Return the last component of a pathname object: either a filename
(a basename) or the last component of the path if it is a directory.
In the latter case, the directory name is followed by a trailing `/'."
  (if (directory-p path)
      (format nil "~A/" (car (last (pathname-directory path))))
      (file-namestring path)))

(defun xdg-config-home ()
  "Return the value of $XDG_CONFIG_HOME, or $HOME/.config if that is unset,
as a pathname object in directory form."
  (let ((home (posix:getenv "HOME"))
        (xdg-config-home (posix:getenv "XDG_CONFIG_HOME")))
    (if xdg-config-home
        (com.gigamonkeys.pathnames:pathname-as-directory xdg-config-home)
        (merge-pathnames
         (make-pathname :directory '(:relative ".config"))
         (com.gigamonkeys.pathnames:pathname-as-directory home)))))


;; Colors as 24-bit RGB or 32-bit RGBA integers (conveniently specified in hex)

(defun rgb-red (color)
  (ldb (byte 8 16) color))

(defun rgb-green (color)
  (ldb (byte 8 8) color))

(defun rgb-blue (color)
  (ldb (byte 8 0) color))

(defun set-source-rgb (cr color)
  (let ((red (/ (rgb-red color) 255.0))
        (green (/ (rgb-green color) 255.0))
        (blue (/ (rgb-blue color) 255.0)))
    (cairo:set-source-rgb cr red green blue)))

(defun rgba-red (color)
  (ldb (byte 8 24) color))

(defun rgba-green (color)
  (ldb (byte 8 16) color))

(defun rgba-blue (color)
  (ldb (byte 8 8) color))

(defun rgba-alpha (color)
  (ldb (byte 8 0) color))

(defun set-source-rgba (cr color)
  (let ((red (/ (rgba-red color) 255.0))
        (green (/ (rgba-green color) 255.0))
        (blue (/ (rgba-blue color) 255.0))
        (alpha (/ (rgba-alpha color) 255.0)))
    (cairo:set-source-rgba cr red green blue alpha)))

(defun rgb-balance (red green blue)
  "Ref. https://stackoverflow.com/questions/141855/programmatically-lighten-a-color"
  (let ((m (max red green blue))
        (s (+ red green blue)))
    (cond ((<= m 255)
           (values red green blue))
          ((>= s (* 3 255))
           (values 255 255 255))
          (t
           (let* ((x (/ (- (* 3 255) s) (- (* 3 m) s)))
                  (gray (- 255 (* x m))))
             (values (+ gray (* x red))
                     (+ gray (* x green))
                     (+ gray (* x blue))))))))

(defun rgb-adjust-lumi (color factor)
  (let ((red (* (rgb-red color) factor))
        (green (* (rgb-green color) factor))
        (blue (* (rgb-blue color) factor)))
    (multiple-value-bind (r g b) (rgb-balance red green blue)
      (+ (* 65536 (truncate r)) (* 256 (truncate g)) (truncate b)))))

(defun resolve-background (background parent)
  (case background
    (:random (random #x1000000))
    ((:parent :inherit) (widget-background parent))
    (t (or background (get-prop-value :ui.widget.background)))))


;; Atom caching

(defvar *atom-code-to-symbol-cache* (make-hash-table :test #'eql))
(defvar *atom-symbol-to-code-cache* (make-hash-table :test #'eq))

(defun intern-atom (sym &optional only-if-exists)
  (let ((code (gethash sym *atom-symbol-to-code-cache*)))
    (unless code
      ;; `sym' is a keyword symbol, e.g., :wm_class -> "WM_CLASS"
      (let ((str (subseq (format nil "~s" sym) 1)))
        (setf code (xlib:intern-atom *dpy* str only-if-exists)
              (gethash sym *atom-symbol-to-code-cache*) code
              (gethash code *atom-code-to-symbol-cache*) sym)))
    code))

(defun decode-atom (code)
  (unless (eql code 0) ;; None
    (let ((sym (gethash code *atom-code-to-symbol-cache*)))
      (unless sym
        (setf sym (intern (xlib:get-atom-name *dpy* code) :keyword)
              (gethash sym *atom-symbol-to-code-cache*) code
              (gethash code *atom-code-to-symbol-cache*) sym))
      sym)))


;; Fonts and text handling

(defstruct font
  (family "Liberation Sans" :type string)
  (size 20 :type fixnum)
  (weight :normal :type symbol)
  (slant :normal :type symbol))

(defun select-font (cr font)
  (with-slots (family size slant weight) font
    (cairo:select-font-face cr family slant weight)
    (cairo:set-font-size cr size)
    (setf *text-extents-cache-font*
          (format nil "~A-~A-~A-~A" family size slant weight))))

(defvar *text-extents-cache* (make-hash-table :test #'equal))
(defvar *text-extents-cache-font*)
(defvar *text-extents-cache-count-threshold* 50000)
(defvar *text-extents-cache-gc-interval* (* 5 60))

(defun clear-text-extents-cache ()
  (clrhash *text-extents-cache*))

(defun gc-text-extents-cache ()
  (when (<= *text-extents-cache-count-threshold*
            (hash-table-count *text-extents-cache*))
    (clear-text-extents-cache))
  nil)

(defun cached-text-extents (cr text)
  (let* ((key (cons *text-extents-cache-font* text))
         (tex (gethash key *text-extents-cache*)))
    (unless tex
      (setf tex (cairo:text-extents-slow cr text)
            (gethash key *text-extents-cache*) tex))
    tex))

(defun text-x (avail-width text-extents x-align padding)
  (cairo:with-text-extents ((xbr ybr width height xadv) text-extents)
    (case x-align
      (:left
       padding)
      (:right
       (- avail-width xadv padding))
      ((:center :middle)
       (truncate (/ (- avail-width xadv) 2))))))

(defun text-y (avail-height font-extents text-extents y-align padding)
  (let ((ascent (cairo:font-extents-ascent font-extents))
        (descent (cairo:font-extents-descent font-extents))
        (row-height (cairo:font-extents-height font-extents)))
    (cairo:with-text-extents ((xbr ybr width height) text-extents)
      (case y-align
        (:top
         (+ padding ascent))
        (:bottom
         (- avail-height descent padding))
      ((:center :middle)
       (truncate (+ (/ (- avail-height row-height) 2) ascent)))))))

(defun layout-line (cr x y width padding ascent line x-align)
  (let* ((tex (cached-text-extents cr line))
         (text-x (+ x (text-x width tex x-align padding)))
         (text-y (+ y ascent)))
    (cairo:move-to cr text-x text-y)
    (cairo:show-text cr line)))

(defun line-width (cr line)
  (cairo:text-extents-x-advance
   (cached-text-extents cr line)))

(defun wrap-line-fit-chars (cr width wrap line acc)
  (if (<= (line-width cr line) width)
      (nreverse (push (cons line :eol) acc))
      ;; Binary search between 1 and (length line)
      (do ((lower 1)
           (upper (length line)))
          ((>= lower (1- upper))
           (push (cons (subseq line 0 lower)
                       (if (= lower (length line)) :eol :char-wrap))
                 acc)
           (wrap-line cr width wrap (subseq line lower) acc))
        (let* ((i (truncate (/ (+ lower upper) 2))))
          (if (<= (line-width cr (subseq line 0 i)) width)
              (setf lower i)
              (setf upper i))))))

(defun wrap-line (cr width wrap line acc)
  "Using cairo context cr, wrap a single line into a list of lines according
to the available width (which is already adjusted to reflect any padding) and
wrap mode. Each item in the resulting list is a pair of string and reason for
line ending, the latter being one of :char-wrap, :word-wrap and :eol."
  (if (= 0 (length line))
      (if (null acc)
          (list (cons "" :eol))
          (nreverse acc))
      (ecase wrap
        (:none
         (list (cons line :eol)))
        (:word
         (loop for end = (length line)
                 then (position #\Space line :from-end t :end end) do
           (let* ((sl (subseq line 0 end))
                  (tex (cached-text-extents cr sl)))
             (when (<= (cairo:text-extents-x-advance tex) width)
               (push (cons sl (if (= end (length line)) :eol :word-wrap)) acc)
               (return (wrap-line cr width wrap
                                  (subseq line (min (length line) (1+ end)))
                                  acc)))
             (when (null end) ;; not a single word fits!
               (return (wrap-line-fit-chars cr width wrap line acc))))))
        (:char
         (wrap-line-fit-chars cr width wrap line acc)))))

(defun wrap-lines (cr width wrap lines)
  (mapcan #'(lambda (ln) (wrap-line cr width wrap ln nil)) lines))

(defun layout-text (cr x y width padding x-align rh ascent lines)
  "Using cairo context cr, layout multi-line text with given rh (row height),
ascent, and lines list with given padding and x-alignment within the rectangle
defined by x, y, width and height, using the current font settings of cr."
  (loop for (ln . br) in lines
        for i = 0 then (1+ i)
        do (layout-line cr x (+ y padding (* i rh))
                        width padding ascent ln x-align)))


(defun find-pos-in-line (cr x line)
  "Return character position best matching x offset from left of line."
  (let* ((char-xs (loop for i from 0 to (length line)
                        collect (line-width cr (subseq line 0 i))))
         (bounds (cdr (mapcar #'(lambda (x y) (truncate (/ (+ x y) 2)))
                              char-xs (cons 0 char-xs)))))
    (or (position x bounds :test #'<=)
        (length line))))


;; Widget drawing helpers

(defvar *border-dark-lumi* 0.6)
(defvar *border-light-lumi* 1.1)

(defun draw-border (cr x y width height border-color border-width border-relief)
  "Using cairo context cr, draw a border within the rectangle defined by x, y,
width and height, with the specified border color, width and relief style.
The latter might be any of: :raised :sunken :ridge :groove :solid. The color
will be interpreted as a base color to derive appropriate shades from; normally,
the widget's background color should be used here."
  (labels
      ((draw-right-bottom (color)
         (cairo:move-to cr (+ x width) y)
         (cairo:rel-line-to cr 0 height)
         (cairo:rel-line-to cr (- width) 0)
         (cairo:rel-line-to cr border-width (- border-width))
         (cairo:rel-line-to cr (- width (* 2 border-width)) 0)
         (cairo:rel-line-to cr 0 (- border-width height))
         (cairo:close-path cr)
         (set-source-rgb cr color)
         (cairo:fill-path cr))
       (draw-left-top (color)
         (cairo:move-to cr x y)
         (cairo:rel-line-to cr width 0)
         (cairo:rel-line-to cr (- border-width) border-width)
         (cairo:rel-line-to cr (- (* 2 border-width) width) 0)
         (cairo:rel-line-to cr 0 (- height (* 2 border-width)))
         (cairo:rel-line-to cr (- border-width) border-width)
         (cairo:close-path cr)
         (set-source-rgb cr color)
         (cairo:fill-path cr)))

    (let ((light (rgb-adjust-lumi border-color *border-light-lumi*))
          (dark (rgb-adjust-lumi border-color *border-dark-lumi*))
          (hw (/ border-width 2)))

      (ecase border-relief
        (:raised
         (draw-right-bottom dark)
         (draw-left-top light))
        (:sunken
         (draw-right-bottom light)
         (draw-left-top dark))
        (:ridge
         (error 'not-yet-implemented))
        (:groove
         (error 'not-yet-implemented))
        (:solid
         (cairo:set-line-width cr border-width)
         (set-source-rgb cr border-color)
         (cairo:rectangle cr (+ x hw) (+ y hw)
                          (- width hw) (- height hw))
         (cairo:stroke-path cr))))))

(defun draw-focus-indicator (cr x y width height &optional (color #x000000))
  "Using cairo context cr, draw a focus indicator occupying the rectangle
defined by x, y, width and height."
  (cairo:rectangle cr (1+ x) (1+ y) (- width 2) (- height 2))
  (cairo:set-dash cr (list 1))
  (cairo:set-line-width cr 0.9)
  (set-source-rgb cr color)
  (cairo:stroke-path cr))

(defun draw-figure (cr x y width height color figure)
  "Using cairo context cr, draw given figure within the rectangle defined by
x, y, width and height, with the specified color."
  (let ((mid-x (+ x (/ width 2)))
        (mid-y (+ y (/ height 2))))
    (set-source-rgb cr color)
    (ecase figure
      (:arrow-up
       (cairo:move-to cr mid-x (+ y (* height 1/3)))
       (cairo:rel-line-to cr (* width -1/4) (* height 1/3))
       (cairo:rel-line-to cr (* width 1/2) 0)
       (cairo:fill-path cr))
      (:arrow-down
       (cairo:move-to cr mid-x (+ y (* height 2/3)))
       (cairo:rel-line-to cr (* width -1/4) (* height -1/3))
       (cairo:rel-line-to cr (* width 1/2) 0)
       (cairo:fill-path cr))
      (:arrow-left
       (cairo:move-to cr (+ x (* width 1/3)) mid-y)
       (cairo:rel-line-to cr (* width 1/3) (* height -1/4))
       (cairo:rel-line-to cr 0 (* height 1/2))
       (cairo:fill-path cr))
      (:arrow-right
       (cairo:move-to cr (+ x (* width 2/3)) mid-y)
       (cairo:rel-line-to cr (* width -1/3) (* height -1/4))
       (cairo:rel-line-to cr 0 (* height 1/2))
       (cairo:fill-path cr))
      (:box-unticked
       (cairo:set-line-width cr 1)
       (cairo:rectangle cr x y width height)
       (cairo:stroke-path cr))
      (:box-ticked
       (cairo:set-line-width cr 1)
       (cairo:rectangle cr x y width height)
       (cairo:stroke-path cr)
       (cairo:set-line-width cr 2)
       (cairo:move-to cr (+ x (* width 1/4)) (* height 2/3))
       (cairo:rel-line-to cr (* width 1/4) (* height 1/5))
       (cairo:rel-line-to cr (* width 1/4) (* height -1/2))
       (cairo:stroke-path cr))
      (:cross
       (cairo:set-line-width cr 2)
       (cairo:move-to cr (+ x (* width 1/4)) (+ y (* height 1/4)))
       (cairo:rel-line-to cr (* width 1/2) (* height 1/2))
       (cairo:move-to cr (+ x (* width 1/4)) (+ y (* height 3/4)))
       (cairo:rel-line-to cr (* width 1/2) (* height -1/2))
       (cairo:stroke-path cr))
      (:plus
       (cairo:set-line-width cr 2)
       (cairo:move-to cr (+ x (* width 1/2)) (+ y (* height 1/4)))
       (cairo:rel-line-to cr 0 (* height 1/2))
       (cairo:move-to cr (+ x (* width 1/4)) (+ y (* height 1/2)))
       (cairo:rel-line-to cr (* width 1/2) 0)
       (cairo:stroke-path cr))
      (:radio-unselected
       (incf mid-x 0.5)
       (incf mid-y 0.5)
       (cairo:set-line-width cr 1)
       (cairo:new-sub-path cr)
       (cairo:arc cr mid-x mid-y (* (min width height) 0.3) 0 (* 2 pi))
       (set-source-rgb cr #x505050)
       (cairo:stroke-path cr))
      (:radio-selected
       (incf mid-x 0.5)
       (incf mid-y 0.5)
       (cairo:set-line-width cr 1)
       (cairo:new-sub-path cr)
       (cairo:arc cr mid-x mid-y (* (min width height) 0.3) 0 (* 2 pi))
       (set-source-rgb cr #x505050)
       (cairo:stroke-path cr)
       (set-source-rgb cr color)
       (cairo:arc cr mid-x mid-y (* (min width height) 0.2) 0 (* 2 pi))
       (cairo:fill-path cr)))))
