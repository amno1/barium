;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Not yet implemented:
;; - cursor blinking while in focus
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

(defclass entry (selection-handler label hscrollable kbd-receiver active-settable)
  ((converter :initform nil :initarg :converter :accessor entry-converter)
   (value :initform nil)
   (cursor-pos :initform 0)
   (selection-start-pos :initform nil)))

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
                                  :leave-window-mask
                                  :button1-motion-mask))))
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
  (update-x-cursor e))

(defmethod update-x-cursor ((e entry))
  (with-slots (active kbd-focus-enabled) e
    (if (and active kbd-focus-enabled)
        (set-cursor e :xc-xterm)
        (unset-cursor e))))

(defmethod (setf active) :after (new-value (e entry))
  (update-x-cursor e))

(defmethod (setf kbd-focus-enabled) :after (new-value (e entry))
  (update-x-cursor e))

(defmethod update-base-size ((e entry))
  (with-slots (text cursor-pos selection-start-pos) e
    (setf cursor-pos (min cursor-pos (length text)))
    (when selection-start-pos
      (setf selection-start-pos (min selection-start-pos (length text)))))
  (call-next-method))

(defmethod set-text ((e entry) new-value)
  (with-slots (text cursor-pos selection-start-pos) e
    (setf text new-value
          cursor-pos (base:clamp 0 cursor-pos (1- (length text))))
    (when selection-start-pos
      (setf selection-start-pos (base:clamp 0 selection-start-pos (1- (length text))))))
  (update-base-size e))

(defmethod draw ((e entry))
  (with-slots (font text padding width height x-align y-align x-scroll
               cursor-pos selection-start-pos) e
    (let ((area-color (widget-background e))
          (show-selection (has-selected e))
          (selection-color (get-prop-value (if (has-kbd-focus e)
                                               :ui.entry.hl-active-color
                                               :ui.entry.hl-inactive-color))))
      (with-cairo (cr e)
        ;; Clear background & draw border
        (set-source-rgb cr area-color)
        (cairo:paint cr)
        (draw-border cr 0 0 width height area-color padding :sunken)
        ;; Apply scroll offsets
        (cairo:translate cr (- x-scroll) 0)
        ;; Render selection and text
        (select-font cr font)
        (let* ((fex (cairo:font-extents cr))
               (tex (cached-text-extents cr text))
               (text-x (text-x width tex x-align padding))
               (text-y (text-y height fex tex y-align padding)))
          (when show-selection
            (let* ((sx (+ text-x 0.5 (line-width cr (subseq text 0 selection-start-pos))))
                   (cx (+ text-x 0.5 (line-width cr (subseq text 0 cursor-pos))))
                   (x1 (min sx cx))
                   (x2 (max sx cx))
                   (width (- x2 x1)))
              (cairo:rectangle cr x1 (1+ padding) width (- height (* 2 padding) 1))
              (set-source-rgb cr selection-color)
              (cairo:fill-path cr)))
          (cairo:move-to cr text-x text-y)
          (set-source-rgb cr (get-color e))
          (cairo:show-text cr text)
          ;; Draw cursor
          (when (and (not show-selection) (has-kbd-focus e))
            (let ((cx (+ text-x 0.5 (line-width cr (subseq text 0 cursor-pos)))))
              (cairo:move-to cr cx (1+ padding))
              (cairo:line-to cr cx (- height padding))
              (set-source-rgb cr (get-prop-value :ui.entry.cursor-color))
              (cairo:set-line-width cr 1)
              (cairo:stroke-path cr))))))))

(defmethod set-x-scroll :after ((e entry) x-scroll)
  (redraw e))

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

(defmethod has-selected ((e entry))
  "Predicate: is there anything selected?"
  (with-slots (cursor-pos selection-start-pos) e
    (and selection-start-pos
         (not (= cursor-pos selection-start-pos)))))

(defmethod get-selected ((e entry))
  "Return text currently selected, or NIL."
  (with-slots (text cursor-pos selection-start-pos) e
    (when (has-selected e)
      (let* ((p1 (min cursor-pos selection-start-pos))
             (p2 (max cursor-pos selection-start-pos)))
        (subseq text p1 p2)))))

(defmethod cut-selected ((e entry))
  "Delete selected part of text."
  (with-slots (text cursor-pos selection-start-pos) e
    (when (has-selected e)
      (let* ((p1 (min cursor-pos selection-start-pos))
             (p2 (max cursor-pos selection-start-pos)))
        (setf text (concatenate 'string
                                (subseq text 0 p1)
                                (subseq text p2))
              cursor-pos p1
              selection-start-pos nil))
      (emit e :text-changed)
      (update-base-size e))))

(defmethod copy-selected ((e entry) selection)
  (when (has-selected e)
    (set-selection e selection (get-selected e))))

(defmethod paste-selection ((e entry) selection)
  (get-selection e selection (lambda (success-p content)
                               (when success-p
                                 (insert-string e content)))))

(defmethod entry.update-cursor ((e entry) x)
  (with-slots (font text cursor-pos padding width x-align x-scroll) e
    (with-cairo (cr e)
      (select-font cr font)
      (let* ((cx (+ x x-scroll))
             (tex (cached-text-extents cr text))
             (text-x (text-x width tex x-align padding)))
        (setf cursor-pos (find-pos-in-line cr (- cx text-x) text))))))

(defmethod on-event ((e entry) (ev button-press-event))
  (with-slots (cursor-pos selection-start-pos) e
    (with-slots (x button) ev
      (entry.update-cursor e x)
      (cond
        ((= button 1)
         (setf selection-start-pos cursor-pos)
         (redraw e))
        ((= button 2)
         (setf selection-start-pos nil)
         (paste-selection e :primary))))))

(defmethod on-event ((e entry) (ev button-release-event))
  (with-slots (button) ev
    (when (= button 1)
      (copy-selected e :primary))))

(defmethod on-event ((e entry) (ev motion-notify-event))
  (with-slots (x) ev
    (entry.update-cursor e x)
    (ensure-cursor-in-view e))
  (redraw e))

(defmethod on-event :after ((e entry) (ev selection-clear-event))
  (with-slots (selection-start-pos) e
    (with-slots (selection) ev
      (when (eq (decode-atom selection) :primary)
        (setf selection-start-pos nil)
        (redraw e)))))

(defmethod ensure-cursor-in-view ((e entry))
  (with-slots (font text cursor-pos x-align padding x-scroll width) e
    (with-cairo (cr e)
      (select-font cr font)
      (let* ((tex (cached-text-extents cr text))
             (text-x (text-x width tex x-align padding))
             (cursor-x (+ text-x 0.5 (line-width cr (subseq text 0 cursor-pos)))))
        (when (or (< cursor-x x-scroll) (<= (+ x-scroll width) cursor-x))
          (set-x-scroll e (max 0 (- cursor-x (/ width 2))))
          (emit e :x-scroll-changed))))))

(defmethod cursor-left ((e entry) &optional keep-selection)
  (with-slots (cursor-pos selection-start-pos) e
    (when (> cursor-pos 0)
      (decf cursor-pos)
      (if keep-selection
          (copy-selected e :primary)
          (setf selection-start-pos nil))
      (ensure-cursor-in-view e)
      (redraw e))))

(defmethod cursor-right ((e entry) &optional keep-selection)
  (with-slots (cursor-pos selection-start-pos text) e
    (when (< cursor-pos (length text))
      (incf cursor-pos)
      (if keep-selection
          (copy-selected e :primary)
          (setf selection-start-pos nil))
      (ensure-cursor-in-view e)
      (redraw e))))

(defmethod cursor-home ((e entry))
  (with-slots (cursor-pos selection-start-pos) e
    (setf cursor-pos 0
          selection-start-pos nil)
    (ensure-cursor-in-view e)
    (redraw e)))

(defmethod cursor-end ((e entry))
  (with-slots (cursor-pos selection-start-pos text) e
    (setf cursor-pos (length text)
          selection-start-pos nil)
    (ensure-cursor-in-view e)
    (redraw e)))

(defmethod insert-character ((e entry) ch)
  (when (has-selected e)
    (cut-selected e))
  (with-slots (cursor-pos text) e
    (setf text (concatenate 'string
                            (subseq text 0 cursor-pos)
                            (coerce (list ch) 'string)
                            (subseq text cursor-pos)))
    (emit e :text-changed)
    (cursor-right e)
    (update-base-size e)))

(defmethod insert-string ((e entry) str)
  (when (has-selected e)
    (cut-selected e))
  (with-slots (cursor-pos selection-start-pos text) e
    (setf text (concatenate 'string
                            (subseq text 0 cursor-pos)
                            str
                            (subseq text cursor-pos)))
    (emit e :text-changed)
    (incf cursor-pos (length str))
    (setf selection-start-pos nil)
    (ensure-cursor-in-view e)
    (redraw e)
    (update-base-size e)))

(defmethod backspace-character ((e entry))
  (if (has-selected e)
      (cut-selected e)
      (with-slots (cursor-pos text) e
        (when (> cursor-pos 0)
          (setf text (concatenate 'string
                                  (subseq text 0 (1- cursor-pos))
                                  (subseq text cursor-pos)))
          (emit e :text-changed)
          (cursor-left e)
          (update-base-size e)))))

(defmethod delete-character ((e entry))
  (if (has-selected e)
      (cut-selected e)
      (with-slots (cursor-pos text) e
        (when (< cursor-pos (length text))
          (setf text (concatenate 'string
                                  (subseq text 0 cursor-pos)
                                  (subseq text (1+ cursor-pos))))
          (emit e :text-changed)
          (update-base-size e)))))

(defmethod on-event ((e entry) (ev key-press-event))
  (with-slots ((fs full-state) state (kc keycode) (ksym keysym) text) ev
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
          ((and (equal state '(:shift)) (eq ksym :insert))
           (paste-selection e :primary)
           t)
          ((and (equal state '(:control)) (eq ksym :c))
           (copy-selected e :clipboard)
           t)
          ((and (equal state '(:control)) (eq ksym :v))
           (paste-selection e :clipboard)
           t)
          ((and (equal state '(:control)) (eq ksym :x))
           (copy-selected e :clipboard)
           (cut-selected e)
           t)
          ((or (eq ksym :shift-l) (eq ksym :shift-r))
           (with-slots (cursor-pos selection-start-pos) e
             (unless selection-start-pos
               (setf selection-start-pos cursor-pos)))
           t)
          ((eq ksym :left)
           (cursor-left e (equal state '(:shift)))
           t)
          ((eq ksym :right)
           (cursor-right e (equal state '(:shift)))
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
           (format t "kc=~A -> ks=~A text=~A fs=~A~%" kc ksym text fs)
           nil))))
