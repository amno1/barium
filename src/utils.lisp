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
       (+ padding xbr))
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

(defmacro set-source-rgb (cr color)
  `(let ((red (/ (xlib:color-red ,color) 255.0d0))
         (green (/ (xlib:color-green ,color) 255.0d0))
         (blue (/ (xlib:color-blue ,color) 255.0d0)))
     (cairo:set-source-rgb ,cr red green blue)))

(defmacro select-font (cr font)
  `(progn
     (cairo:select-font-face ,cr (font-family ,font) (font-slant ,font)
                             (font-weight ,font))
     (cairo:set-font-size ,cr (coerce (font-size ,font) 'double-float))))
