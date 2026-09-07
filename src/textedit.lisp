;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Not yet implemented:
;; - cursor blinking while in focus

(defstruct te.cursor
  (pos 0 :type real)
  (row 0 :type real)
  (col 0 :type real)
  (x 0 :type real)
  (y 0 :type real))

(defmethod te.cursor-compare ((c1 te.cursor) (c2 te.cursor))
  (with-slots ((p1 pos)) c1
    (with-slots ((p2 pos)) c2
      (< p1 p2))))

(defclass textedit (selection-handler textview kbd-receiver active-settable)
  ((cursor :initform (make-te.cursor))
   (selection-start :initform nil)))

(defmethod initialize-instance :around
    ((te textedit)
     &rest args
     &key (font (get-prop-value :ui.entry.font))
       (color (get-prop-value :ui.entry.text-color))
       (text "") (padding 4)
       (x-align :left) (y-align :top)
       (background (get-prop-value :ui.entry.background))
       event-flags)

  (let ((evf (union event-flags '(:button1-motion-mask))))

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
  (update-base-size te)
  (update-x-cursor te))

(defmethod update-x-cursor ((te textedit))
  (with-slots (active kbd-focus-enabled) te
    (if (and active kbd-focus-enabled)
        (set-cursor te :xc-xterm)
        (unset-cursor te))))

(defmethod (setf active) :after (new-value (te textedit))
  (update-x-cursor te))

(defmethod (setf kbd-focus-enabled) :after (new-value (te textedit))
  (update-x-cursor te))

(defmethod update-base-size ((te textedit))
  (call-next-method)
  (with-slots (cursor selection-start) te
    (on-cursor-pos-update te cursor)
    (on-cursor-pos-update te selection-start)))

(defmethod set-text ((te textedit) new-value)
  (with-slots (text cursor selection-start) te
    (setf text new-value)
    (with-slots ((cursor-pos pos)) cursor
      (setf cursor-pos (base:clamp 0 cursor-pos (1- (length text)))))
    (when selection-start
      (with-slots ((cursor-pos pos)) selection-start
        (setf cursor-pos (base:clamp 0 cursor-pos (1- (length text)))))))
  (update-base-size te))

(defmethod on-event :before ((te textedit) (e resize-event))
  (with-slots (cursor selection-start) te
    (on-cursor-pos-update te cursor)
    (on-cursor-pos-update te selection-start)))

(defmethod draw ((te textedit))
  (with-slots (font text color width height base-width x-align padding
               x-scroll y-scroll rh ascent lines cursor selection-start) te
    (with-cairo (cr te)
      ;; Clear background
      (set-source-rgb cr (widget-background te))
      (cairo:paint cr)

      ;; Apply scroll offsets
      (cairo:translate cr (- x-scroll) (- y-scroll))

      (let ((show-selection (has-selected te))
            (selection-color (get-prop-value (if (has-kbd-focus te)
                                                 :ui.entry.hl-active-color
                                                 :ui.entry.hl-inactive-color))))
        ;; Draw selection background
        (when show-selection
          (let* ((cursors (sort (list cursor selection-start) #'te.cursor-compare))
                 (c1 (first cursors))
                 (c2 (second cursors)))
            (with-slots ((row1 row) (x1 x) (y1 y)) c1
              (with-slots ((row2 row) (x2 x) (y2 y)) c2
                (cond
                  ((= row1 row2)
                   (cairo:rectangle cr x1 y1 (- x2 x1) rh)
                   (set-source-rgb cr selection-color)
                   (cairo:fill-path cr))
                  (t
                   (cairo:rectangle cr x1 y1 (- width padding x1) rh)
                   (set-source-rgb cr selection-color)
                   (cairo:fill-path cr)

                   (cairo:rectangle cr padding (+ y1 rh) (- width (* 2 padding))
                                    (* rh (- row2 row1 1)))
                   (set-source-rgb cr selection-color)
                   (cairo:fill-path cr)

                   (cairo:rectangle cr padding y2 (- x2 padding) rh)
                   (set-source-rgb cr selection-color)
                   (cairo:fill-path cr)))))))

        ;; Render text
        (select-font cr font)
        (set-source-rgb cr color)
        (layout-text cr 0 0 base-width padding x-align
                     rh ascent lines)

        ;; Draw cursor
        (when (and (not show-selection) (has-kbd-focus te))
          (with-slots ((cursor-x x) (cursor-y y)) cursor
            (cairo:move-to cr (+ 0.5 cursor-x) cursor-y)
            (cairo:line-to cr (+ 0.5 cursor-x) (+ rh cursor-y))
            (set-source-rgb cr (get-prop-value :ui.entry.cursor-color))
            (cairo:set-line-width cr 1)
            (cairo:stroke-path cr)))))

    (with-cairo (cr te)
      (draw-border cr 0 0 width height (widget-background te)
                   (max 0 (- padding 2)) :sunken))))

(defmethod focus-changed-hook ((te textedit))
  (redraw te))

(defmethod has-selected ((te textedit))
  "Predicate: is there anything selected?"
  (with-slots (cursor selection-start) te
    (when selection-start
      (with-slots ((cursor-pos pos)) cursor
        (with-slots ((selection-start-pos pos)) selection-start
          (not (= cursor-pos selection-start-pos)))))))

(defmethod get-selected ((te textedit))
  "Return text currently selected, or NIL."
  (with-slots (text cursor selection-start) te
    (when (has-selected te)
      (with-slots ((cursor-pos pos)) cursor
        (with-slots ((selection-start-pos pos)) selection-start
          (let* ((p1 (min cursor-pos selection-start-pos))
                 (p2 (max cursor-pos selection-start-pos)))
            (subseq text p1 p2)))))))

(defmethod cut-selected ((te textedit))
  "Delete selected part of text."
  (with-slots (text cursor selection-start) te
    (when (has-selected te)
      (with-slots ((cursor-pos pos)) cursor
        (with-slots ((selection-start-pos pos)) selection-start
          (let* ((p1 (min cursor-pos selection-start-pos))
                 (p2 (max cursor-pos selection-start-pos)))
            (setf text (concatenate 'string
                                    (subseq text 0 p1)
                                    (subseq text p2))
                  cursor-pos p1
                  selection-start nil))
          (emit te :text-changed)
          (update-base-size te))))))

(defmethod copy-selected ((te textedit) selection)
  (when (has-selected te)
    (set-selection te selection (get-selected te))))

(defmethod paste-selection ((te textedit) selection)
  (get-selection te selection (lambda (success-p content)
                                (when success-p
                                  (insert-string te content)))))

(defmethod te.update-cursor ((te textedit) x y)
  (with-slots (font padding rh lines x-scroll y-scroll cursor) te
    (with-slots ((cursor-row row) (cursor-x x)) cursor
      (let ((cx (+ x x-scroll))
            (cy (+ y y-scroll)))
        (with-cairo (cr te)
          (select-font cr font)
          (loop for row below (length lines)
                until (< cy (+ padding (* (1+ row) rh)))
                finally (setf cursor-row row)))
        (setf cursor-x cx))
      (find-cursor-pos te cursor)
      (on-cursor-pos-update te cursor))))

(defmethod on-event ((te textedit) (ev button-press-event))
  (with-slots (cursor selection-start) te
    (with-slots (x y button) ev
      (te.update-cursor te x y)
      (cond
        ((= button 1)
         (setf selection-start (copy-structure cursor))
         (redraw te))
        ((= button 2)
         (setf selection-start nil)
         (paste-selection te :primary))))))

(defmethod on-event ((te textedit) (ev button-release-event))
  (with-slots (button) ev
    (when (= button 1)
      (copy-selected te :primary))))

(defmethod on-event ((te textedit) (ev motion-notify-event))
  (with-slots (x y) ev
    (te.update-cursor te x y))
  (redraw te))

(defmethod on-event :after ((te textedit) (ev selection-clear-event))
  (with-slots (selection-start) te
    (with-slots (selection) ev
      (when (eq (decode-atom selection) :primary)
        (setf selection-start nil)
        (redraw te)))))

(defun te.rowlen (ln br)
  (+ (length ln) (if (eq br :char-wrap) 0 1)))

(defmethod ensure-cursor-in-view ((te textedit))
  (with-slots (cursor x-scroll y-scroll width height rh) te
    (with-slots ((cursor-x x) (cursor-y y)) cursor
      (when (or (< cursor-x x-scroll) (<= (+ x-scroll width) cursor-x))
        (set-x-scroll te (max 0 (- cursor-x (/ width 2))))
        (emit te :x-scroll-changed))
      (when (or (< cursor-y y-scroll) (< (+ y-scroll height) (+ cursor-y rh)))
        (set-y-scroll te (max 0 (- cursor-y (/ height 2))))
        (emit te :y-scroll-changed)))))

(defmethod on-cursor-pos-update ((te textedit) (cursor (eql nil)))
  ;; No-op
  )
(defmethod on-cursor-pos-update ((te textedit) (cursor te.cursor))
  "Comupte cursor slots {row,col,x,y} based on its pos."
  (with-slots (font padding base-width x-align rh lines) te
    (with-slots ((cursor-pos pos) (cursor-row row) (cursor-col col)
                             (cursor-x x) (cursor-y y)) cursor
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
          (setf cursor-x (+ text-x (cairo:text-extents-x-advance tex-sl)))))))
  (ensure-cursor-in-view te))

(defmethod find-cursor-pos ((te textedit) (cursor te.cursor))
  "Based on cursor slots row and x, find best pos."
  (with-slots (font padding base-width x-align rh lines) te
    (with-slots ((cursor-pos pos) (cursor-row row) (cursor-x x) (cursor-y y)) cursor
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
          (setf cursor-pos (+ pos-row pos-offset)))))))

(defmethod cursor-left ((te textedit) &optional keep-selection)
  (with-slots (cursor selection-start) te
    (with-slots ((cursor-pos pos)) cursor
      (when (> cursor-pos 0)
        (decf cursor-pos)
        (on-cursor-pos-update te cursor)
        (if keep-selection
            (copy-selected te :primary)
            (setf selection-start nil))
        (redraw te)))))

(defmethod cursor-right ((te textedit) &optional keep-selection)
  (with-slots (cursor selection-start text) te
    (with-slots ((cursor-pos pos)) cursor
      (when (< cursor-pos (length text))
        (incf cursor-pos)
        (on-cursor-pos-update te cursor)
        (if keep-selection
            (copy-selected te :primary)
            (setf selection-start nil))
        (redraw te)))))

(defmethod cursor-up ((te textedit) &optional keep-selection)
  (with-slots (cursor selection-start) te
    (with-slots ((cursor-row row)) cursor
      (when (> cursor-row 0)
        (decf cursor-row)
        (find-cursor-pos te cursor)
        (on-cursor-pos-update te cursor)
        (if keep-selection
            (copy-selected te :primary)
            (setf selection-start nil))
        (redraw te)))))

(defmethod cursor-down ((te textedit) &optional keep-selection)
  (with-slots (cursor selection-start) te
    (with-slots ((cursor-row row)) cursor
      (incf cursor-row)
      (find-cursor-pos te cursor)
      (on-cursor-pos-update te cursor)
      (if keep-selection
          (copy-selected te :primary)
          (setf selection-start nil))
      (redraw te))))

(defmethod insert-character ((te textedit) ch)
  (when (has-selected te)
    (cut-selected te))
  (with-slots (cursor text) te
    (with-slots ((cursor-pos pos)) cursor
      (setf text (concatenate 'string
                              (subseq text 0 cursor-pos)
                              (coerce (list ch) 'string)
                              (subseq text cursor-pos)))
      (emit te :text-changed)
      (update-state te)
      (cursor-right te))))

(defmethod insert-string ((te textedit) str)
  (when (has-selected te)
    (cut-selected te))
  (with-slots (cursor selection-start text) te
    (with-slots ((cursor-pos pos)) cursor
      (setf text (concatenate 'string
                              (subseq text 0 cursor-pos)
                              str
                              (subseq text cursor-pos)))
      (emit te :text-changed)
      (update-state te)
      (incf cursor-pos (length str))
      (on-cursor-pos-update te cursor)
      (setf selection-start nil)
      (redraw te))))

(defmethod backspace-character ((te textedit))
  (if (has-selected te)
      (cut-selected te)
      (with-slots (cursor text) te
        (with-slots ((cursor-pos pos)) cursor
          (when (> cursor-pos 0)
            (setf text (concatenate 'string
                                    (subseq text 0 (1- cursor-pos))
                                    (subseq text cursor-pos)))
            (emit te :text-changed)
            (update-state te)
            (cursor-left te))))))

(defmethod delete-character ((te textedit))
  (if (has-selected te)
      (cut-selected te)
      (with-slots (cursor text) te
        (with-slots ((cursor-pos pos)) cursor
          (when (< cursor-pos (length text))
            (setf text (concatenate 'string
                                    (subseq text 0 cursor-pos)
                                    (subseq text (1+ cursor-pos))))
            (emit te :text-changed)
            (update-state te)
            (on-cursor-pos-update te cursor) ;; N.B.: possible wrapping changes!
            (redraw te))))))

(defmethod on-event ((te textedit) (ev key-press-event))
  (with-slots ((fs full-state) state (kc keycode) (ksym keysym) text) ev
    (cond ((and (null state) (eq ksym :backspace))
           (backspace-character te)
           t)
          ((and (null state) (eq ksym :delete))
           (delete-character te)
           t)
          ((and (equal state '(:shift)) (eq ksym :insert))
           (paste-selection te :primary)
           t)
          ((and (equal state '(:control)) (eq ksym :c))
           (copy-selected te :clipboard)
           t)
          ((and (equal state '(:control)) (eq ksym :v))
           (paste-selection te :clipboard)
           t)
          ((and (equal state '(:control)) (eq ksym :x))
           (copy-selected te :clipboard)
           (cut-selected te)
           t)
          ((or (eq ksym :shift-l) (eq ksym :shift-r))
           (with-slots (cursor selection-start) te
             (unless selection-start
               (setf selection-start (copy-structure cursor))))
           t)
          ((eq ksym :left)
           (cursor-left te (equal state '(:shift)))
           t)
          ((eq ksym :right)
           (cursor-right te (equal state '(:shift)))
           t)
          ((eq ksym :up)
           (cursor-up te (equal state '(:shift)))
           t)
          ((eq ksym :down)
           (cursor-down te (equal state '(:shift)))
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
           (format t "kc=~A -> ks=~A text=~A fs=~A~%" kc ksym text fs)
           nil))))
