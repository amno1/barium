;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Not yet implemented:
;; - emitting signals (text changed)
;; - auto-scrolling when cursor would move outside view
;; - cursor blinking while in focus
;; - selection support

(defclass textedit (textview kbd-receiver)
  ((focus-key :initform nil :accessor textedit-focus-key)
   (cursor-pos :initform 0 :accessor textedit-cursor-pos)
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
       (background (get-prop-value :ui.entry.background))
       event-flags)

  (let ((evf (union event-flags '(:focus-change-mask
                                  :key-press-mask
                                  :key-release-mask
                                  :button-press-mask
                                  :button-release-mask))))
    (setf (getf args :font) font
          (getf args :color) color
          (getf args :text) text
          (getf args :padding) padding
          (getf args :x-align) x-align
          (getf args :y-align) y-align
          (getf args :background) background
          (getf args :event-flags) evf)
    (apply #'call-next-method te args)))

(defmethod initialize-instance :after
    ((te textedit)
     &key)
  (make-xic te)
  (with-slots (font padding) te
    (with-cairo (cr te)
      (select-font cr font)
      (let* ((fex (cairo:font-extents cr))
             (height (cairo:font-extents-height fex))
             (xadv (cairo:font-extents-max-x-advance fex)))
        (setf (base-width te) (truncate (max 1 (+ (* 2 padding) (* 5 xadv))))
              (base-height te) (truncate (max 1 (+ (* 2 padding) height)))))))
  (set-cursor te :xc-xterm))

;; No base-size change for now
(defmethod update-base-size ((te textedit))
  (on-cursor-pos-update te)
  (redraw te))

(defmethod on-event :after ((te textedit) (e resize-event))
  (on-cursor-pos-update te))

(defmethod (setf label-padding) :after (new-padding (te textedit))
  (on-cursor-pos-update te))

(defmethod (setf label-x-align) :after (new-x-align (te textedit))
  (on-cursor-pos-update te))

(defmethod (setf label-y-align) :after (new-y-align (te textedit))
  (on-cursor-pos-update te))

(defmethod (setf textview-wrap) :after (new-wrap (te textedit))
  (on-cursor-pos-update te))

(defmethod draw ((te textedit))
  (with-slots (font text wrap width height x-align y-align padding
               focus-key cursor-x cursor-y) te
    (let ((area-color (widget-background te)))
      (with-cairo (cr te)
        ;; Clear background & draw border
        (set-source-rgb cr area-color)
        (cairo:paint cr)
        (draw-border cr 0 0 width height area-color
                     (max 0 (- padding 2)) :sunken)
        ;; Render text
        (select-font cr font)
        (set-source-rgb cr (label-color te))
        (layout-text cr 0 0 width height padding
                     text wrap x-align y-align)
        ;; Draw cursor
        (when focus-key
          (let* ((fex (cairo:font-extents cr))
                 (rh (cairo:font-extents-height fex)))
            (cairo:move-to cr (+ 0.5 cursor-x) cursor-y)
            (cairo:line-to cr (+ 0.5 cursor-x) (+ rh cursor-y))
            (set-source-rgb cr (get-prop-value :ui.entry.cursor-color))
            (cairo:set-line-width cr 1)
            (cairo:stroke-path cr)))))))

(defmethod on-event :before ((te textedit) (ev focus-in-event))
  (setf (textedit-focus-key te) t)
  (redraw te))

(defmethod on-event :before ((te textedit) (ev focus-out-event))
  (setf (textedit-focus-key te) nil)
  (redraw te))

(defmethod on-event :before ((te textedit) (ev button-press-event))
  (with-slots (font text wrap width height y-align padding
               cursor-pos cursor-row cursor-x) te
    (with-slots (x y) ev
      (with-cairo (cr te)
        (select-font cr font)
        (let* ((fex (cairo:font-extents cr))
               (rh (cairo:font-extents-height fex))
               (hard-lines (strtok text #\Newline))
               (lines (wrap-lines cr (- width (* 2 padding)) wrap hard-lines))
               (y-offset (row-y-offset y-align padding height (length lines) rh)))
          (loop for row below (length lines)
                until (< y (+ y-offset (* (1+ row) rh)))
                finally (setf cursor-row row))))
      (setf cursor-x x)))
  (find-cursor-pos te)
  (on-cursor-pos-update te)
  (redraw te))

(defmethod on-event :before ((te textedit) (ev button-release-event)))

(defun rowlen (ln br)
  (+ (length ln) (if (eq br :char-wrap) 0 1)))

(defmethod on-cursor-pos-update ((te textedit))
  "Comupte cursor-{row,col,x,y} based on cursor-pos"
  (with-slots (font text padding width height x-align y-align wrap
               cursor-pos cursor-row cursor-col cursor-x cursor-y) te
    (with-cairo (cr te)
      (select-font cr font)
      (let* ((fex (cairo:font-extents cr))
             (rh (cairo:font-extents-height fex))
             (hard-lines (strtok text #\Newline))
             (lines (wrap-lines cr (- width (* 2 padding)) wrap hard-lines))
             (y-offset (row-y-offset y-align padding height (length lines) rh)))
        (loop for (ln . br) in lines
              for row = 0 then (1+ row)
              for rowlen = (rowlen ln br) then (rowlen ln br)
              and start = 0 then (+ start rowlen)
              for end = (rowlen ln br) then (+ end (rowlen ln br))
              until (and (<= start cursor-pos) (< cursor-pos end))
              finally (setf cursor-row row
                            cursor-col (- cursor-pos start)))
        (setf cursor-y (+ y-offset (* cursor-row rh)))
        (let* ((ln (car (nth cursor-row lines)))
               (sl (subseq ln 0 (min cursor-col (length ln))))
               (tex-sl (cairo:text-extents cr sl))
               (tex (cairo:text-extents cr ln))
               (text-x (text-x width tex x-align padding)))
          (setf cursor-x (+ text-x (cairo:text-extents-x-advance tex-sl))))))))

(defmethod find-cursor-pos ((te textedit))
  "Based on cursor-row and cursor-x, find best cursor-pos."
  (with-slots (font text padding width height x-align y-align wrap
               cursor-pos cursor-row cursor-x cursor-y) te
    (with-cairo (cr te)
      (select-font cr font)
      (let* ((hard-lines (strtok text #\Newline))
             (lines (wrap-lines cr (- width (* 2 padding)) wrap hard-lines))
             (pos-row (loop for (ln . br) in lines
                            for row = 0 then (1+ row)
                            for rowlen = (rowlen ln br) then (rowlen ln br)
                            and start = 0 then (+ start rowlen)
                            until (= row cursor-row)
                            finally (progn
                                      ;; in case cursor-row was out of range:
                                      (setf cursor-row row)
                                      (return start))))
             (ln (car (nth cursor-row lines)))
             (tex (cairo:text-extents cr ln))
             (text-x (text-x width tex x-align padding))
             (pos-offset (find-pos-in-line cr (- cursor-x text-x) ln)))
        (setf cursor-pos (+ pos-row pos-offset))))))

(defmethod cursor-left ((te textedit))
  (with-slots (cursor-pos) te
    (when (> cursor-pos 0)
      (decf cursor-pos)
      (on-cursor-pos-update te)
      (redraw te))))

(defmethod cursor-right ((te textedit))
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
    (cursor-right te)))

(defmethod backspace-character ((te textedit))
  (with-slots (cursor-pos text) te
    (when (> cursor-pos 0)
      (setf text (concatenate 'string
                              (subseq text 0 (1- cursor-pos))
                              (subseq text cursor-pos)))
      (cursor-left te))))

(defmethod delete-character ((te textedit))
  (with-slots (cursor-pos text) te
    (when (< cursor-pos (length text))
      (setf text (concatenate 'string
                              (subseq text 0 cursor-pos)
                              (subseq text (1+ cursor-pos))))
      (on-cursor-pos-update te) ;; N.B.: possible wrapping changes!
      (redraw te))))

(defmethod on-event :before ((te textedit) (ev key-press-event))
  ;;(format t "textedit: ~A~%" ev)
  (with-slots (state (kc keycode) (ksym keysym) text) ev
    (cond ((eq ksym :backspace)
           (backspace-character te))
          ((eq ksym :delete)
           (delete-character te))
          ((eq ksym :left)
           (cursor-left te))
          ((eq ksym :right)
           (cursor-right te))
          ((eq ksym :up)
           (cursor-up te))
          ((eq ksym :down)
           (cursor-down te))
          ((eq ksym :return)
           (insert-character te #\Newline))
          ((and (stringp text)
                (not (member :control state))
                (not (member :alt state)))
           (insert-character te (char text 0)))
          (t
           (format t "kc=~A -> ks=~A text=~A~%" kc ksym text)))))

(defmethod on-event :before ((te textedit) (ev key-release-event)))
