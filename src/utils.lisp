;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Internal helper functions

(defun count-evt (tab evt)
  (let ((cnt (or (gethash evt tab) 0)))
    (setf (gethash evt tab) (1+ cnt))))

(defun print-hash-table (tab)
  (loop
    for k being the hash-keys in tab using (hash-value v)
    do (format t "~&~A -> ~A~%" k v)))

(defun strtok (str delim)
  (loop for start = 0 then (1+ finish)
        for finish = (position delim str :start start)
        collecting (subseq str start finish)
        until (null finish)))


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


;; Fonts and text handling

(defstruct font
  (family "Liberation Sans" :type string)
  (size 20 :type fixnum)
  (weight :normal :type symbol)
  (slant :normal :type symbol))

(defun select-font (cr font)
  (cairo:select-font-face cr (font-family font) (font-slant font) (font-weight font))
  (cairo:set-font-size cr (font-size font)))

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
  (let* ((tex (cairo:text-extents cr line))
         (text-x (+ x (text-x width tex x-align padding)))
         (text-y (+ y ascent)))
    (cairo:move-to cr text-x text-y)
    (cairo:show-text cr line)))

(defun wrap-line-fit-chars (cr width wrap line acc)
  (loop for i from (length line) downto 1 do
    (let* ((chunk (subseq line 0 i))
           (tex (cairo:text-extents cr chunk)))
      (when (or (= i 1) (<= (cairo:text-extents-x-advance tex) width))
        (push (cons chunk (if (= i (length line)) :eol :char-wrap)) acc)
        (return (wrap-line cr width wrap (subseq line i) acc))))))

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
                  (tex (cairo:text-extents cr sl)))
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

(defun row-y-offset (y-align padding height n-lines row-height)
  (ecase y-align
    (:top
     padding)
    (:bottom
     (- height padding (* n-lines row-height)))
    ((:center :middle)
     (/ (- height (* n-lines row-height)) 2))))

(defun layout-text (cr x y width height padding text wrap x-align y-align)
  "Using cairo context cr, layout multi-line text with given wrap mode and
x- and y-alignment within the rectangle defined by x, y, width and height,
using the current font settings of cr."
  (let* ((fex (cairo:font-extents cr))
         (rh (cairo:font-extents-height fex))
         (ascent (cairo:font-extents-ascent fex))
         (hard-lines (strtok text #\Newline))
         (lines (wrap-lines cr (- width (* 2 padding)) wrap hard-lines))
         (y-offset (row-y-offset y-align padding height (length lines) rh)))
    (loop for (ln . br) in lines
          for i = 0 then (1+ i)
          do (layout-line cr x (+ y y-offset (* i rh))
                          width padding ascent ln x-align))))


(defun find-pos-in-line (cr x line)
  "Return character position best matching x offset from left of line."
  (let* ((char-xs (loop for i from 0 to (length line)
                        collect (cairo:text-extents-x-advance
                                 (cairo:text-extents cr (subseq line 0 i)))))
         (bounds (cdr (mapcar #'(lambda (x y) (truncate (/ (+ x y) 2)))
                              char-xs (cons 0 char-xs)))))
    (or (position x bounds :test #'<=)
        (length line))))


;; Widget drawing helpers

(defun draw-border (cr x y width height border-color border-width border-relief)
  "Using cairo context cr, draw a border within the rectangle defined by x, y,
width and height, with the specified border color, width and relief style.
The latter might be any of: :raised :sunken :ridge :groove :solid. The color
will be interpreted as a base color to derive appropriate shades from; normally,
the widget's background color should be used here."
  (let ((light (rgb-adjust-lumi border-color 1.1))
        (dark (rgb-adjust-lumi border-color 0.6))
        (hw (/ border-width 2)))
    (ecase border-relief
      (:raised
       (cairo:set-line-width cr border-width)
       ;; Draw right & bottom borders
       (set-source-rgb cr dark)
       (cairo:move-to cr (+ x hw) (+ y height (- hw)))
       (cairo:line-to cr (+ x width (- hw)) (+ y height (- hw)))
       (cairo:line-to cr (+ x width (- hw)) (+ y hw))
       (cairo:stroke-path cr)
       ;; Draw left & top borders
       (set-source-rgb cr light)
       (cairo:move-to cr (+ x hw) (+ y height (- hw)))
       (cairo:line-to cr (+ x hw) (+ y hw))
       (cairo:line-to cr (+ x width (- hw)) (+ y hw))
       (cairo:stroke-path cr))
      (:sunken
       (cairo:set-line-width cr border-width)
       ;; Draw right & bottom borders
       (set-source-rgb cr light)
       (cairo:move-to cr (+ x hw) (+ y height (- hw)))
       (cairo:line-to cr (+ x width (- hw)) (+ y height (- hw)))
       (cairo:line-to cr (+ x width (- hw)) (+ y hw))
       (cairo:stroke-path cr)
       ;; Draw left & top borders
       (set-source-rgb cr dark)
       (cairo:move-to cr (+ x hw) (+ y height (- hw)))
       (cairo:line-to cr (+ x hw) (+ y hw))
       (cairo:line-to cr (+ x width (- hw)) (+ y hw))
       (cairo:stroke-path cr))
      (:ridge
       'nyi)
      (:groove
       'nyi)
      (:solid
       (cairo:set-line-width cr border-width)
       (set-source-rgb cr border-color)
       (cairo:rectangle cr (+ x hw) (+ y hw)
                        (- width hw) (- height hw))
       (cairo:stroke-path cr)))))

(defun draw-focus-indicator (cr x y width height)
  "Using cairo context cr, draw a focus indicator occupying the rectangle
defined by x, y, width and height."
  (cairo:rectangle cr x y width height)
  (cairo:set-dash cr (list 1))
  (cairo:set-line-width cr 0.9)
  (set-source-rgb cr #x000000)
  (cairo:stroke-path cr))


;; Simple popup dialogs

(defun popup-choice-dialog (parent fg-color bg-color text &rest choices)
  "Pop up a dialog on parent with the given colors and text. Present the user
with clickable choices (buttons) below the text. Each choice is a pair of &rest
arguments: a string to put on the button and a lambda to invoke in case the user
clicked on that choice. These lambdas should contain whatever continuation is
appropriate for each choice. The easy way is to emit signals on a main widget
to be bound to in other parts of the program."
  (let* ((qp (xlib:query-pointer (context-dpy *context*) (widget-xwin parent)))
         (popup (make-instance 'top-window
                               :popup-for parent
                               :x (getf qp :win-x) :y (getf qp :win-y)
                               :border-width 5 :border-color bg-color))
         (label (make-instance 'label :parent popup :text text :x-align :center
                                      :background bg-color :color fg-color
                                      :padding 10)))

    (grid-attach label 1 1 :colspan (/ (length choices) 2))
    (loop for btxt in choices by #'cddr
          for bfn in (cdr choices) by #'cddr
          for col = 1 then (1+ col) do
            (let ((btn (make-instance 'button :parent popup :text btxt))
                  (fn bfn))
              (bind btn :clicked
                    #'(lambda (w)
                        (declare (ignore w))
                        (close-window popup)
                        (when fn
                          (funcall fn))))
              (grid-attach btn 2 col)
              (grid-col-configure popup col :weight 1)))

    (show popup)))
