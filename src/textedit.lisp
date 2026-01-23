;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Not yet implemented:
;; - auto-scrolling when cursor would move outside view
;; - cursor blinking while in focus
;; - selection support

(defclass textedit (textview kbd-receiver)
  ((cursor-pos :initform 0 :accessor textedit-cursor-pos)
   (cursor-row :initform 0 :accessor textedit-cursor-row)
   (cursor-col :initform 0 :accessor textedit-cursor-col)
   (cursor-x :initform 0 :accessor textedit-cursor-x)
   (cursor-y :initform 0 :accessor textedit-cursor-y)))

(defmethod initialize-instance :around
    ((te textedit)
     &rest args
     &key (font (get-prop-value :ui.entry.font))
       (color (get-prop-value :ui.entry.text-color))
       (text "") (padding 4)
       (x-align :left) (y-align :top)
       (background (get-prop-value :ui.entry.background)))

  (setf (getf args :font) font
        (getf args :color) color
        (getf args :text) text
        (getf args :padding) padding
        (getf args :x-align) x-align
        (getf args :y-align) y-align
        (getf args :background) background)
  (apply #'call-next-method te args))

(defmethod initialize-instance :after
    ((te textedit)
     &key)
  (make-xic te)
  (update-base-size te)
  (set-cursor te :xc-xterm))

(defmethod update-base-size ((te textedit))
  (call-next-method)
  (on-cursor-pos-update te))

(defmethod set-text ((te textedit) new-value)
  (with-slots (text cursor-pos) te
    (setf text new-value
          cursor-pos (clamp 0 cursor-pos (1- (length text)))))
  (update-base-size te))

(defmethod on-event :before ((te textedit) (e resize-event))
  (on-cursor-pos-update te))

(defmethod draw ((te textedit))
  (with-slots (font text color width height base-width x-align padding
               x-scroll y-scroll rh ascent lines cursor-x cursor-y) te
    (with-cairo (cr te)
      ;; Clear background
      (set-source-rgb cr (widget-background te))
      (cairo:paint cr)

      ;; Apply scroll offsets
      (cairo:translate cr (- x-scroll) (- y-scroll))

      ;; Render text
      (select-font cr font)
      (set-source-rgb cr color)
      (layout-text cr 0 0 base-width padding x-align
                   rh ascent lines)

      ;; Draw cursor
      (when (has-kbd-focus te)
        (cairo:move-to cr (+ 0.5 cursor-x) cursor-y)
        (cairo:line-to cr (+ 0.5 cursor-x) (+ rh cursor-y))
        (set-source-rgb cr (get-prop-value :ui.entry.cursor-color))
        (cairo:set-line-width cr 1)
        (cairo:stroke-path cr)))

    (with-cairo (cr te)
      (draw-border cr 0 0 width height (widget-background te)
                   (max 0 (- padding 2)) :sunken))))

(defmethod focus-changed-hook ((te textedit))
  (redraw te))

(defmethod on-event ((te textedit) (ev button-press-event))
  (with-slots (font padding rh lines x-scroll y-scroll
               cursor-pos cursor-row cursor-x) te
    (with-slots (x y) ev
      (let ((cx (+ x x-scroll))
            (cy (+ y y-scroll)))
        (with-cairo (cr te)
          (select-font cr font)
          (loop for row below (length lines)
                until (< cy (+ padding (* (1+ row) rh)))
                finally (setf cursor-row row)))
        (setf cursor-x cx))))
  (find-cursor-pos te)
  (on-cursor-pos-update te)
  (redraw te))

(defmethod on-event ((te textedit) (ev button-release-event)))

(defun te.rowlen (ln br)
  (+ (length ln) (if (eq br :char-wrap) 0 1)))

(defmethod ensure-cursor-in-view ((te textedit))
  (with-slots (cursor-x cursor-y x-scroll y-scroll width height rh) te
    (when (or (< cursor-x x-scroll) (<= (+ x-scroll width) cursor-x))
      (set-x-scroll te (- cursor-x (/ width 2)))
      (emit te :x-scroll-changed))
    (when (or (< cursor-y y-scroll) (< (+ y-scroll height) (+ cursor-y rh)))
      (set-y-scroll te (- cursor-y (/ height 2)))
      (emit te :y-scroll-changed))))

(defmethod on-cursor-pos-update ((te textedit))
  "Comupte cursor-{row,col,x,y} based on cursor-pos"
  (with-slots (font padding base-width x-align rh lines
               cursor-pos cursor-row cursor-col cursor-x cursor-y) te
    (with-cairo (cr te)
      (select-font cr font)
      (loop for (ln . br) in lines
            for row = 0 then (1+ row)
            for rowlen = (te.rowlen ln br) then (te.rowlen ln br)
            and start = 0 then (+ start rowlen)
            for end = (te.rowlen ln br) then (+ end (te.rowlen ln br))
            until (and (<= start cursor-pos) (< cursor-pos end))
            finally (setf cursor-row row
                          cursor-col (- cursor-pos start)))
      (setf cursor-y (+ padding (* cursor-row rh)))
      (let* ((ln (car (nth cursor-row lines)))
             (sl (subseq ln 0 (min cursor-col (length ln))))
             (tex-sl (cached-text-extents cr sl))
             (tex (cached-text-extents cr ln))
             (text-x (text-x base-width tex x-align padding)))
        (setf cursor-x (+ text-x (cairo:text-extents-x-advance tex-sl)))))
    (ensure-cursor-in-view te)))

(defmethod find-cursor-pos ((te textedit))
  "Based on cursor-row and cursor-x, find best cursor-pos."
  (with-slots (font padding base-width x-align rh lines
               cursor-pos cursor-row cursor-x cursor-y) te
    (with-cairo (cr te)
      (select-font cr font)
      (let* ((pos-row (loop for (ln . br) in lines
                            for row = 0 then (1+ row)
                            for rowlen = (te.rowlen ln br) then (te.rowlen ln br)
                            and start = 0 then (+ start rowlen)
                            until (= row cursor-row)
                            finally (progn
                                      ;; in case cursor-row was out of range:
                                      (setf cursor-row row)
                                      (return start))))
             (ln (car (nth cursor-row lines)))
             (tex (cached-text-extents cr ln))
             (text-x (text-x base-width tex x-align padding))
             (pos-offset (find-pos-in-line cr (- cursor-x text-x) ln)))
        (setf cursor-pos (+ pos-row pos-offset))))))

(defmethod cursor-left ((te textedit) &optional keep-selection)
  (with-slots (cursor-pos) te
    (when (> cursor-pos 0)
      (decf cursor-pos)
      (on-cursor-pos-update te)
      (redraw te))))

(defmethod cursor-right ((te textedit) &optional keep-selection)
  (with-slots (cursor-pos text) te
    (when (< cursor-pos (length text))
      (incf cursor-pos)
      (on-cursor-pos-update te)
      (redraw te))))

(defmethod cursor-up ((te textedit))
  (with-slots (cursor-pos cursor-row cursor-x) te
    (when (> cursor-row 0)
      (decf cursor-row)
      (find-cursor-pos te)
      (on-cursor-pos-update te)
      (redraw te))))

(defmethod cursor-down ((te textedit))
  (with-slots (cursor-pos cursor-row cursor-x) te
    (incf cursor-row)
    (find-cursor-pos te)
    (on-cursor-pos-update te)
    (redraw te)))

(defmethod insert-character ((te textedit) ch)
  (with-slots (cursor-pos text) te
    (setf text (concatenate 'string
                            (subseq text 0 cursor-pos)
                            (coerce (list ch) 'string)
                            (subseq text cursor-pos)))
    (emit te :text-changed)
    (update-state te)
    (cursor-right te)))

(defmethod backspace-character ((te textedit))
  (with-slots (cursor-pos text) te
    (when (> cursor-pos 0)
      (setf text (concatenate 'string
                              (subseq text 0 (1- cursor-pos))
                              (subseq text cursor-pos)))
      (emit te :text-changed)
      (update-state te)
      (cursor-left te))))

(defmethod delete-character ((te textedit))
  (with-slots (cursor-pos text) te
    (when (< cursor-pos (length text))
      (setf text (concatenate 'string
                              (subseq text 0 cursor-pos)
                              (subseq text (1+ cursor-pos))))
      (emit te :text-changed)
      (update-state te)
      (on-cursor-pos-update te) ;; N.B.: possible wrapping changes!
      (redraw te))))

(defmethod on-event ((te textedit) (ev key-press-event))
  ;;(format t "textedit: ~A~%" ev)
  (with-slots (state (kc keycode) (ksym keysym) text) ev
    (cond ((and (null state) (eq ksym :backspace))
           (backspace-character te)
           t)
          ((and (null state) (eq ksym :delete))
           (delete-character te)
           t)
          ((and (null state) (eq ksym :left))
           (cursor-left te)
           t)
          ((and (null state) (eq ksym :right))
           (cursor-right te)
           t)
          ((and (null state) (eq ksym :up))
           (cursor-up te)
           t)
          ((and (null state) (eq ksym :down))
           (cursor-down te)
           t)
          ((and (null state) (eq ksym :return))
           (insert-character te #\Newline)
           t)
          ((and (or (null state) (equal state '(:shift)))
                (stringp text)
                (graphic-char-p (char text 0)))
           (insert-character te (char text 0))
           t)
          (t
           (format t "kc=~A -> ks=~A text=~A~%" kc ksym text)
           nil))))
