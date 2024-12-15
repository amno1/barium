(in-package #:barium)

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

(defun text-x (avail-width text-extents x-align padding)
  (cairo:with-text-extents ((xbr ybr width height) text-extents)
    (case x-align
      (:left
       (- padding xbr))
      (:right
       (- avail-width width padding))
      ((:center :middle)
       (truncate (- (/ (- avail-width width) 2) xbr))))))

(defun text-y (avail-height text-extents y-align padding)
  (cairo:with-text-extents ((xbr ybr width height) text-extents)
    (case y-align
      (:top
       (- padding ybr))
      (:bottom
       (- avail-height ybr height padding))
      ((:center :middle)
       (truncate (- (/ (- avail-height height) 2) ybr))))))

(defmacro select-font (cr font)
  `(progn
     (cairo:select-font-face ,cr (font-family ,font) (font-slant ,font)
                             (font-weight ,font))
     (cairo:set-font-size ,cr (font-size ,font))))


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
       (cairo:move-to cr (+ x hw) (- height hw))
       (cairo:line-to cr (- width hw) (- height hw))
       (cairo:line-to cr (- width hw) (+ y hw))
       (cairo:stroke-path cr)
       ;; Draw left & top borders
       (set-source-rgb cr light)
       (cairo:move-to cr (+ x hw) (- height hw 1))
       (cairo:line-to cr (+ x hw) (+ y hw))
       (cairo:line-to cr (- width hw 1) (+ y hw))
       (cairo:stroke-path cr))
      (:sunken
       (cairo:set-line-width cr border-width)
       ;; Draw right & bottom borders
       (set-source-rgb cr light)
       (cairo:move-to cr (+ x hw) (- height hw))
       (cairo:line-to cr (- width hw) (- height hw))
       (cairo:line-to cr (- width hw) (+ y hw))
       (cairo:stroke-path cr)
       ;; Draw left & top borders
       (set-source-rgb cr dark)
       (cairo:move-to cr (+ x hw) (- height hw))
       (cairo:line-to cr (+ x hw) (+ y hw))
       (cairo:line-to cr (- width hw 1) (+ y hw))
       (cairo:stroke-path cr))
      (:ridge
       'nyi)
      (:groove
       'nyi)
      (:solid
       (cairo:set-line-width cr border-width)
       (set-source-rgb cr border-color)
       (cairo:rectangle cr (+ x hw) (+ y hw) (- width hw) (- height hw))
       (cairo:stroke-path cr)))))
