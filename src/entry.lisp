;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Not yet implemented:
;; - auto-scrolling left and right, when cursor would move outside view
;; - cursor blinking while in focus
;; - selection support
;; - custom display, e.g., password input

;; The entry supports validating and converting the input text to some
;; bespoke format. Invalid inputs will be rejected. To activate this,
;; just set the `converter' slot to an appropriate function.
;;
;; Below you can see predefined value converters ready to use.
;; Create your own custom one (named or anonymous) based on these.
;;
;; Each converter takes the text content and returns a pair of values:
;; - converted value (if conversion was successful) or else an error string
;; - success of conversion: boolean
;;
;; N.B.: the value can be of any type; any conversion or format normalization
;; can be hooked in, not just numbers.
(defun entry-convert-integer (text)
  (handler-case
      (let ((v (parse-integer text :junk-allowed nil)))
        (values v t))
    (error () (values "Not an integer" nil))))

(defun entry-convert-number (text)
  (handler-case
      (let* ((*read-eval* nil))
        (multiple-value-bind (val pos)
            (read-from-string text nil nil :preserve-whitespace t)
          (if (and (numberp val) (>= pos (length text)))
              (values val t)
              (error "not-a-number"))))
    (error () (values "Not a number" nil))))

(defclass entry (selection-handler label kbd-receiver)
  ((converter :initform nil :initarg :converter :accessor entry-converter)
   (value :initform nil)
   (cursor-pos :initform 0)))

(defmethod print-slots :after ((e entry) stream)
  (with-slots (cursor-pos) e
    (format stream " CURSOR-POS=~A" cursor-pos)))

(defmethod initialize-instance :around
    ((e entry)
     &rest args
     &key (font (get-prop-value :ui.entry.font))
       (color (get-prop-value :ui.entry.text-color))
       (text "") (padding 2)
       (x-align :left) (y-align :middle)
       (background (get-prop-value :ui.entry.background))
       event-flags)

  (let ((evf (union event-flags '(:enter-window-mask
                                  :leave-window-mask))))
    (setf (getf args :font) font
          (getf args :color) color
          (getf args :text) text
          (getf args :padding) padding
          (getf args :x-align) x-align
          (getf args :y-align) y-align
          (getf args :background) background
          (getf args :event-flags) evf)
    (apply #'call-next-method e args)))

(defmethod initialize-instance :after
    ((e entry)
     &key)
  (make-xic e)
  (with-slots (text cursor-pos) e
    (setf cursor-pos (length text)))
  (update-base-size e)
  (set-cursor e :xc-xterm))

(defmethod update-base-size ((e entry))
  (with-slots (text cursor-pos) e
    (setf cursor-pos (min cursor-pos (length text))))
  (call-next-method))

(defmethod set-text ((e entry) new-value)
  (with-slots (text cursor-pos) e
    (setf text new-value
          cursor-pos (clamp 0 cursor-pos (1- (length text)))))
  (update-base-size e))

(defmethod draw ((e entry))
  (with-slots (font text padding width height x-align y-align cursor-pos) e
    (let ((area-color (widget-background e)))
      (with-cairo (cr e)
        ;; Clear background & draw border
        (set-source-rgb cr area-color)
        (cairo:paint cr)
        (draw-border cr 0 0 width height area-color padding :sunken)
        ;; Render text
        (select-font cr font)
        (let* ((fex (cairo:font-extents cr))
               (tex (cached-text-extents cr text))
               (text-x (text-x width tex x-align padding))
               (text-y (text-y height fex tex y-align padding)))
          (cairo:move-to cr text-x text-y)
          (set-source-rgb cr (get-color e))
          (cairo:show-text cr text)
          ;; Draw cursor
          (when (has-kbd-focus e)
            (let ((cx (+ text-x 0.5 (line-width cr (subseq text 0 cursor-pos)))))
              (cairo:move-to cr cx (1+ padding))
              (cairo:line-to cr cx (- height padding))
              (set-source-rgb cr (get-prop-value :ui.entry.cursor-color))
              (cairo:set-line-width cr 1)
              (cairo:stroke-path cr))))))))

(defmethod convert ((e entry))
  (with-slots (text value converter) e
    (if converter
        (multiple-value-bind (result valid) (funcall converter text)
          (if valid
              (setf value result)
              (popup-validation-failure e result))
          valid)
        (progn
          (setf value text)
          t))))

(defmethod focus-leave-hook ((e entry))
  (with-signal-on-value-change (e value :value-entered)
    (convert e)))

(defmethod set-text ((e entry) new-text)
  (with-signal-on-value-change (e text :text-changed)
    (call-next-method))
  (with-signal-on-value-change (e value :value-entered)
    (convert e)))

(defmethod get-value ((e entry))
  (convert e)
  (slot-value e 'value))

(defmethod focus-changed-hook ((e entry))
  (redraw e))

(defmethod on-event ((e entry) (ev button-press-event))
  (with-slots (font text cursor-pos padding width x-align) e
    (with-slots (x) ev
      (with-cairo (cr e)
        (select-font cr font)
        (let* ((tex (cached-text-extents cr text))
               (text-x (text-x width tex x-align padding))
               (pos-offset (find-pos-in-line cr (- x text-x) text)))
          (setf cursor-pos pos-offset)))))
  (redraw e))

(defmethod cursor-left ((e entry))
  (with-slots (cursor-pos) e
    (when (> cursor-pos 0)
      (decf cursor-pos)
      (redraw e))))

(defmethod cursor-right ((e entry))
  (with-slots (cursor-pos text) e
    (when (< cursor-pos (length text))
      (incf cursor-pos)
      (redraw e))))

(defmethod cursor-home ((e entry))
  (with-slots (cursor-pos) e
    (setf cursor-pos 0)
    (redraw e)))

(defmethod cursor-end ((e entry))
  (with-slots (cursor-pos text) e
    (setf cursor-pos (length text))
    (redraw e)))

(defmethod insert-character ((e entry) ch)
  (with-slots (cursor-pos text) e
    (setf text (concatenate 'string
                            (subseq text 0 cursor-pos)
                            (coerce (list ch) 'string)
                            (subseq text cursor-pos)))
    (emit e :text-changed)
    (cursor-right e)
    (update-base-size e)))

(defmethod backspace-character ((e entry))
  (with-slots (cursor-pos text) e
    (when (> cursor-pos 0)
      (setf text (concatenate 'string
                              (subseq text 0 (1- cursor-pos))
                              (subseq text cursor-pos)))
      (emit e :text-changed)
      (cursor-left e)
      (update-base-size e))))

(defmethod delete-character ((e entry))
  (with-slots (cursor-pos text) e
    (when (< cursor-pos (length text))
      (setf text (concatenate 'string
                              (subseq text 0 cursor-pos)
                              (subseq text (1+ cursor-pos))))
      (emit e :text-changed)
      (update-base-size e))))

(defmethod on-event ((e entry) (ev key-press-event))
  (with-slots (state (kc keycode) (ksym keysym) text) ev
    (cond ((eq ksym :return)
           (when (convert e)
             (emit e :value-entered)
             (kbd-arbiter-focus-next (slot-value e 'kbd-arbiter)))
           t)
          ((eq ksym :backspace)
           (backspace-character e)
           t)
          ((eq ksym :delete)
           (delete-character e)
           t)
          ((eq ksym :left)
           (cursor-left e)
           t)
          ((eq ksym :right)
           (cursor-right e)
           t)
          ((or (eq ksym :home)
               (and (equal state '(:control)) (eq ksym :a)))
           (cursor-home e)
           t)
          ((or (eq ksym :end)
               (and (equal state '(:control)) (eq ksym :e)))
           (cursor-end e)
           t)
          ((and (or (null state) (equal state '(:shift)))
                (stringp text)
                (graphic-char-p (char text 0)))
           (insert-character e (char text 0))
           t)
          (t
           (format t "kc=~A -> ks=~A text=~A~%" kc ksym text)
           nil))))
