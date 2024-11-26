(in-package #:barium)

;; Not yet implemented:
;; - emitting signals (text changed)
;; - auto-scrolling left and right, when cursor would move outside view
;; - cursor blinking while in focus
;; - selection support
;; - custom display, e.g., password input

(defclass entry (label kbd-receiver)
  ((focus-key :initform nil :accessor entry-focus-key)
   (cursor-pos :initform 0 :accessor entry-cursor-pos)
   (font-extents :initform nil :accessor entry-font-extents)))

(defmethod print-slots :after ((e entry) stream)
  (with-slots (focus-key cursor-pos) e
    (format stream " FOCUS-KEY=~A CURSOR-POS=~A"
            focus-key cursor-pos)))

(defmethod initialize-instance :around
    ((e entry)
     &rest args
     &key (font (make-font)) (text "") (chars 20) (padding 2)
       (x-align :left) (y-align :bottom) (background #xffffff)
       (event-flags '(:structure-notify-mask
                      :exposure-mask
                      :enter-window-mask
                      :leave-window-mask
                      :focus-change-mask
                      :key-press-mask
                      :key-release-mask
                      :button-press-mask
                      :button-release-mask)))

    (setf (getf args :text) text
          (getf args :padding) padding
          (getf args :x-align) x-align
          (getf args :y-align) y-align
          (getf args :background) background
          (getf args :font) font
          (getf args :chars) chars
          (getf args :event-flags) event-flags)
    (apply #'call-next-method e args))

(defmethod initialize-instance :after
    ((e entry)
     &key chars)
  (with-slots (font padding) e
    (with-cairo (cr e)
      (select-font cr font)
      (let* ((fex (cairo:font-extents cr))
             (height (cairo:font-extents-height fex))
             (xadv (cairo:font-extents-max-x-advance fex)))
        (setf (entry-font-extents e) fex
              (base-width e) (truncate (max 1 (+ (* 2 padding) (* chars xadv))))
              (base-height e) (truncate (max 1 (+ (* 2 padding) height)))))))
  (set-cursor e :xc-xterm))

;; Override label method to protect from size changes triggered by text change
(defmethod update-base-size ((e entry)))

(defmethod draw ((e entry))
  (with-slots (font text padding width height x-align y-align
               focus-key cursor-pos (fex font-extents)) e
    (let* ((area-color (widget-background e))
           (border-lt-color #x999999)
           (border-rb-color #xe6e6e6))
      (with-cairo (cr e)
        ;; Clear background
        (set-source-rgb cr area-color)
        (cairo:paint cr)
        ;; Draw right & bottom borders
        (set-source-rgb cr border-rb-color)
        (cairo:move-to cr 0.5d0 (- height 0.5d0))
        (cairo:line-to cr (- width 0.5d0) (- height 0.5d0))
        (cairo:line-to cr (- width 0.5d0) 0.5d0)
        (cairo:stroke-path cr)
        ;; Draw left & top borders
        (set-source-rgb cr border-lt-color)
        (cairo:move-to cr 0.5d0 (- height 1.5d0))
        (cairo:line-to cr 0.5d0 0.5d0)
        (cairo:line-to cr (- width 1.5d0) 0.5d0)
        (cairo:stroke-path cr)
        ;; Render text
        (select-font cr font)
        (let* ((tex (cairo:text-extents cr text))
               (text-x (text-x width tex x-align padding))
               (text-y (+ (cairo:font-extents-ascent fex) padding)))
          (cairo:move-to cr (coerce text-x 'double-float) (coerce text-y 'double-float))
          (set-source-rgb cr #x000000)
          (cairo:show-text cr text))
        ;; Draw cursor
        (when focus-key
          (let* ((tx (cairo:text-extents cr (subseq text 0 cursor-pos)))
                 (cx (+ padding (cairo:text-extents-x-advance tx))))
            (cairo:move-to cr cx (+ 1.5d0 (coerce padding 'double-float)))
            (cairo:line-to cr cx (- height padding 1.5d0))
            (cairo:stroke-path cr)))))))

(defmethod on-event :before ((e entry) (ev focus-in-event))
  (setf (entry-focus-key e) t)
  (redraw e))

(defmethod on-event :before ((e entry) (ev focus-out-event))
  (setf (entry-focus-key e) nil)
  (redraw e))

(defmethod on-event :before ((e entry) (ev button-press-event))
  (with-slots (font text cursor-pos padding) e
    (with-slots (x) ev
      (with-cairo (cr e)
        (select-font cr font)
        (let* ((click-x (- x padding))
               (char-xs (loop for i from 0 to (length text)
                              collect (cairo:text-extents-x-advance
                                       (cairo:text-extents cr (subseq text 0 i)))))
               (bounds (cdr (mapcar #'(lambda (x y) (truncate (/ (+ x y) 2)))
                                    char-xs (cons 0 char-xs)))))
          (setf cursor-pos (or (position click-x bounds :test #'<=)
                               (length text)))))))
  (redraw e))

(defmethod on-event :before ((e entry) (ev button-release-event)))

(defun cursor-left (e)
  (with-slots (cursor-pos) e
    (when (> cursor-pos 0)
      (decf cursor-pos)
      (redraw e))))

(defun cursor-right (e)
  (with-slots (cursor-pos text) e
    (when (< cursor-pos (length text))
      (incf cursor-pos)
      (redraw e))))

(defun insert-character (e ch)
  (with-slots (cursor-pos text) e
    (setf text (concatenate 'string
                            (subseq text 0 cursor-pos)
                            (coerce (list ch) 'string)
                            (subseq text cursor-pos)))
    (cursor-right e)))

(defun backspace-character (e)
  (with-slots (cursor-pos text) e
    (when (> cursor-pos 0)
      (setf text (concatenate 'string
                              (subseq text 0 (1- cursor-pos))
                              (subseq text cursor-pos)))
      (cursor-left e))))

(defun delete-character (e)
  (with-slots (cursor-pos text) e
    (when (< cursor-pos (length text))
      (setf text (concatenate 'string
                              (subseq text 0 cursor-pos)
                              (subseq text (1+ cursor-pos))))
      (redraw e))))

(defmethod on-event :before ((e entry) (ev key-press-event))
  (format t "entry: ~A~%" ev)
  (with-slots (state (kc keycode) (ksym keysym) text) ev
    (cond ((eq ksym :backspace)
           (backspace-character e))
          ((eq ksym :delete)
           (delete-character e))
          ((eq ksym :left)
           (cursor-left e))
          ((eq ksym :right)
           (cursor-right e))
          ((and (stringp text)
                (zerop (logand state (logior 4 8))))
           (insert-character e (char text 0)))
          (t
           (format t "kc=~A -> ks=~A text=~A~%" kc ksym text)))))

(defmethod on-event :before ((e entry) (ev key-release-event)))
