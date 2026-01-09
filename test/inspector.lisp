;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

;; (ql:quickload :closer-mop)
;; (closer-mop:class-slots (find-class 'ba:widget))
;; (closer-mop:class-direct-superclasses (find-class 'ba:widget))
;; (closer-mop:class-direct-subclasses (find-class 'ba:widget))

(defun get-window-tree (dpy xwin)
  (let* ((tree (xlib:query-tree dpy xwin))
         (widget (ba::get-widget xwin))
         (children (mapcar #'(lambda (w) (get-window-tree dpy w))
                           (getf tree :children))))
    (if widget
        (cons widget children)
        (cons :xwin (cons xwin children)))))

(define-barium-test test-inspector ()
  (with-objects
      (shooting)
      ((win window :width 800 :height 500 :title "inspector | Barium test")
       (sel-btn button :parent win :text "Select target...")
       (sb scrollbox :parent win :hscroll :auto :vscroll :auto)
       (msg textview :parent sb :background #xffffff :text ""
                     :font (make-font :size 18) :wrap :none)
       (close button :parent win :text "Close"))

    (with-signal sel-btn :clicked
      (set-x-align msg :center)
      (set-y-align msg :center)
      (set-text msg "Click on window to inspect...")
      (setf shooting t)
      (set-cursor win :xc-cross)
      (grab-input win))

    (with-event (win button-press-event ())
      (when shooting
        (ungrab-input win)
        (unset-cursor win)
        (setf shooting nil)
        (let* ((qp (xlib:query-pointer ba::*dpy* ba::*root-window*))
               (xwin (getf qp :child))
               (prop-codes (xlib:list-properties ba::*dpy* xwin))
               (props (loop for p in prop-codes collect (decode-atom p)))
               (tree (get-window-tree ba::*dpy* xwin)))

          ;; Some test code to read window properties ...
          (format t "~&xwin: ~A props: ~S~%" xwin props)
          (loop for prop in props do
            (let ((wp (xlib:get-window-property
                       ba::*dpy* xwin (intern-atom prop) 0 256 nil 0)))
              (setf (getf wp :type) (decode-atom (getf wp :type))
                    (getf wp :data) (trivial-utf-8:utf-8-bytes-to-string (getf wp :data)))
              (format t "~&  ~S: ~S~%" prop wp)))

          (format t "~&max-request-size = ~A~%" (xlib:max-request-size ba::*dpy*))
          (format t "~&extended-max-request-size = ~A~%" (xlib:extended-max-request-size ba::*dpy*))

          (set-x-align msg :left)
          (set-y-align msg :top)
          (set-text msg (format nil "~s" tree)))))

    (with-signal close :clicked
      (close-window win))

    (grid-pack win :columns 2 (sb :colspan 2) sel-btn close)
    (grid-col-configure-all win :weight 1)
    (grid-row-configure win 1 :weight 1)

    (show win)))
