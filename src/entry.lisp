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

(defclass entry (label kbd-receiver)
  ((converter :initform nil :initarg :converter :accessor entry-converter)
   (value :initform nil)
   (focus-key :initform nil)
   (cursor-pos :initform 0)))

(defmethod print-slots :after ((e entry) stream)
  (with-slots (focus-key cursor-pos) e
    (format stream " FOCUS-KEY=~A CURSOR-POS=~A"
            focus-key cursor-pos)))

(defmethod initialize-instance :around
    ((e entry)
     &rest args
     &key (font (get-prop-value :ui.entry.font))
       (color (get-prop-value :ui.entry.text-color))
       (text "") (chars 10) (padding 2)
       (x-align :left) (y-align :middle)
       (background (get-prop-value :ui.entry.background))
       event-flags)

  (let ((evf (union event-flags '(:enter-window-mask
                                  :leave-window-mask
                                  :focus-change-mask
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
          (getf args :chars) chars
          (getf args :event-flags) evf)
    (apply #'call-next-method e args)))

(defmethod initialize-instance :after
    ((e entry)
     &key chars)
  (make-xic e)
  (with-slots (font text padding cursor-pos) e
    (with-cairo (cr e)
      (select-font cr font)
      (let* ((fex (cairo:font-extents cr))
             (height (cairo:font-extents-height fex))
             (tex (cairo:text-extents cr "W"))
             (xadv (cairo:text-extents-x-advance tex)))
        (setf (base-width e) (truncate (max 1 (+ (* 2 padding) (* chars xadv))))
              (base-height e) (truncate (max 1 (+ (* 2 padding) height))))))
    (setf cursor-pos (length text)))
  (set-cursor e :xc-xterm))

;; Override label method to protect from size changes triggered by text change
(defmethod update-base-size ((e entry))
  (with-slots (text cursor-pos) e
    (setf cursor-pos (min cursor-pos (length text))))
  (redraw e))

(defmethod draw ((e entry))
  (with-slots (font text padding width height x-align y-align
               focus-key cursor-pos) e
    (let ((area-color (widget-background e)))
      (with-cairo (cr e)
        ;; Clear background & draw border
        (set-source-rgb cr area-color)
        (cairo:paint cr)
        (draw-border cr 0 0 width height area-color padding :sunken)
        ;; Render text
        (select-font cr font)
        (let* ((fex (cairo:font-extents cr))
               (tex (cairo:text-extents cr text))
               (text-x (text-x width tex x-align padding))
               (text-y (text-y height fex tex y-align padding)))
          (cairo:move-to cr text-x text-y)
          (set-source-rgb cr (label-color e))
          (cairo:show-text cr text))
        ;; Draw cursor
        (when focus-key
          (let* ((tx (cairo:text-extents cr (subseq text 0 cursor-pos)))
                 (cx (+ padding 0.5
                        (cairo:text-extents-x-advance tx))))
            (cairo:move-to cr cx (+ 1 padding))
            (cairo:line-to cr cx (- height padding))
            (set-source-rgb cr (get-prop-value :ui.entry.cursor-color))
            (cairo:set-line-width cr 1)
            (cairo:stroke-path cr)))))))

(defmethod convert ((e entry))
  (with-slots (text value converter) e
    (if converter
        (multiple-value-bind (result valid) (funcall converter text)
          (if valid
              (setf value result)
              (progn
                (setf value nil)
                (popup-validation-failure e result)))
          valid)
        (progn
          (setf value text)
          t))))

(defmethod focus-leave-hook ((e entry))
  (when (convert e)
    (emit e :value-entered)
    t))

(defmethod get-value ((e entry))
  (convert e)
  (slot-value e 'value))

(defmethod on-event :before ((e entry) (ev focus-in-event))
  (with-slots (focus-key) e
    (setf focus-key t)
    (redraw e)))

(defmethod on-event :before ((e entry) (ev focus-out-event))
  (with-slots (focus-key) e
    (setf focus-key nil)
    (redraw e)))

(defmethod on-event :before ((e entry) (ev button-press-event))
  (with-slots (font text cursor-pos padding) e
    (with-slots (x) ev
      (with-cairo (cr e)
        (select-font cr font)
        (setf cursor-pos (find-pos-in-line cr (- x padding) text)))))
  (redraw e))

(defmethod on-event :before ((e entry) (ev button-release-event)))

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
    (cursor-right e)))

(defmethod backspace-character ((e entry))
  (with-slots (cursor-pos text) e
    (when (> cursor-pos 0)
      (setf text (concatenate 'string
                              (subseq text 0 (1- cursor-pos))
                              (subseq text cursor-pos)))
      (emit e :text-changed)
      (cursor-left e))))

(defmethod delete-character ((e entry))
  (with-slots (cursor-pos text) e
    (when (< cursor-pos (length text))
      (setf text (concatenate 'string
                              (subseq text 0 cursor-pos)
                              (subseq text (1+ cursor-pos))))
      (emit e :text-changed)
      (redraw e))))

(defmethod on-event :before ((e entry) (ev key-press-event))
  (with-slots (state (kc keycode) (ksym keysym) text) ev
    (cond ((eq ksym :return)
           (when (convert e)
             (emit e :value-entered)
             (kbd-arbiter-focus-next (slot-value e 'kbd-arbiter))))
          ((eq ksym :backspace)
           (backspace-character e))
          ((eq ksym :delete)
           (delete-character e))
          ((eq ksym :left)
           (cursor-left e))
          ((eq ksym :right)
           (cursor-right e))
          ((or (eq ksym :home)
               (and (equal state '(:control)) (eq ksym :a)))
           (cursor-home e))
          ((or (eq ksym :end)
               (and (equal state '(:control)) (eq ksym :e)))
           (cursor-end e))
          ((and (stringp text)
                (not (member :control state))
                (not (member :alt state)))
           (insert-character e (char text 0)))
          (t
           (format t "kc=~A -> ks=~A text=~A~%" kc ksym text)))))

(defmethod on-event :before ((e entry) (ev key-release-event)))
