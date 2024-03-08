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

;; Colors

(defun color-red (color)
  (ldb (byte 8 16) color))

(defun color-green (color)
  (ldb (byte 8 8) color))

(defun color-blue (color)
  (ldb (byte 8 0) color))

(defun make-xlib-color (c)
  (xlib::make-color-from-ints :red (* 255 (color-red c))
                              :green (* 255 (color-green c))
                              :blue (* 255 (color-blue c))))

;; Fonts and text handling

(defvar *font* "liberation sans-12")

(defun get-xft-font (font)
  (xft-font-open-name (context-dpy *context*)
                      (context-screen *context*)
                      (or font *font*)))

(defun text-x (avail-width text-extents x-align padding)
  (case x-align
    (:left
     (+ padding (getf text-extents :x)))
    (:right
     (- avail-width (getf text-extents :width) padding))
    ((:center :middle)
     (truncate (+ (getf text-extents :x)
                  (/ (- avail-width (getf text-extents :width)) 2))))))

(defun text-y (avail-height text-extents y-align padding)
  (case y-align
    (:top
     (+ padding (getf text-extents :y)))
    (:bottom
     (+ avail-height (getf text-extents :y)
        (- (getf text-extents :height))
        (- padding)))
    ((:center :middle)
     (truncate (+ (getf text-extents :y)
                  (/ (- avail-height (getf text-extents :height)) 2))))))
