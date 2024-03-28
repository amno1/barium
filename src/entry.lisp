(in-package #:barium)

;; Not yet implemented:
;; - emitting signals (text changed)
;; - auto-scrolling left and right, when cursor would move outside view
;; - cursor blinking while in focus
;; - selection support
;; - custom display, e.g., password input

(defclass entry (label kbd-receiver)
  ((focus-key :initform nil :accessor entry-focus-key)
   (cursor-pos :initform 0 :accessor entry-cursor-pos)))

(defmethod print-slots :after ((e entry) stream)
  (with-slots (focus-key cursor-pos) e
    (format stream " FOCUS-KEY=~A CURSOR-POS=~A"
            focus-key cursor-pos)))

(defmethod initialize-instance :around
    ((e entry)
     &rest args
     &key font (text "") (chars 20) (padding 2)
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

  (let* ((xft-font (get-xft-font font))
         (dpy (context-dpy *context*))
         (tex (xft:text-extents dpy xft-font "Z"))
         (width (max 1 (+ (* 2 padding) (* chars (getf tex :width)))))
         (height (max 1 (+ 7 (* 2 padding) (getf tex :height)))))

    (setf (getf args :text) text
          (getf args :padding) padding
          (getf args :x-align) x-align
          (getf args :y-align) y-align
          (getf args :background) background
          (getf args :base-width) width
          (getf args :base-height) height
          (getf args :event-flags) event-flags)
    (apply #'call-next-method (cons e args))))

(defmethod initialize-instance :after
    ((e entry)
     &key)

  (set-cursor e :xc-xterm))

(defmethod draw ((e entry))
  (with-slots (xwin width height font text
               (dw xft-draw) (exts text-extents) x-align y-align padding
               focus-key cursor-pos) e
    (let* ((area-color (widget-background e))
           (border-lt-gc (make-gc :foreground #x999999))
           (border-rb-gc (make-gc :foreground #xe6e6e6))
           (cursor-gc (make-gc :foreground #x000000))
           (text-x (text-x width exts x-align padding))
           (text-y (- (text-y height exts y-align padding) 4)))
      (xlib:draw-lines (context-dpy *context*) xwin border-rb-gc
                       (list 0 (1- height) (1- width) (1- height) (1- width) 0))
      (xlib:draw-lines (context-dpy *context*) xwin border-lt-gc
                       (list 0 (1- height) 0 0 (1- width) 0))
      (xft:draw-rect dw area-color 1 1 (- width 2) (- height 2))
      (xft:draw-string dw font #x000000 text-x text-y text)
      (when focus-key
        (let* ((dpy (context-dpy *context*))
               (tx (xft:text-extents dpy font (subseq text 0 cursor-pos)))
               (cx (+ padding (getf tx :x-off))))
          (xlib:draw-line (context-dpy *context*) xwin cursor-gc
                          cx padding cx (- height padding 1)))))))

(defmethod on-focus-in :before ((e entry) params)
  (setf (entry-focus-key e) t)
  (queue-redraw e))

(defmethod on-focus-out :before ((e entry) params)
  (setf (entry-focus-key e) nil)
  (queue-redraw e))

(defmethod on-button-press :before ((e entry) params)
  (format t "entry: button-press ~A~%" params)
  (with-slots (font text cursor-pos padding) e
    (let* ((dpy (context-dpy *context*))
           (click-x (- (third params) padding))
           (char-xs (loop for i from 0 to (length text)
                          collect (getf (xft:text-extents dpy font (subseq text 0 i))
                                        :x-off)))
           (bounds (cdr (mapcar #'(lambda (x y) (truncate (/ (+ x y) 2)))
                                char-xs (cons 0 char-xs)))))
      (setf cursor-pos (or (position click-x bounds :test #'<=)
                           (length text)))
      (queue-redraw e))))

(defmethod on-button-release :before ((e entry) params))

(defun cursor-left (e)
  (with-slots (cursor-pos) e
    (when (> cursor-pos 0)
      (decf cursor-pos)
      (queue-redraw e))))

(defun cursor-right (e)
  (with-slots (cursor-pos text) e
    (when (< cursor-pos (length text))
      (incf cursor-pos)
      (queue-redraw e))))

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
      (queue-redraw e))))

(defmethod on-key-press :before ((e entry) params)
  (format t "entry: key-press ~A~%" params)
  (let* ((state (first params))
         (kc (second params))
         (ks (third params))
         (text (fourth params)))
    (cond ((eq ks :backspace)
           (backspace-character e))
          ((eq ks :delete)
           (delete-character e))
          ((eq ks :left)
           (cursor-left e))
          ((eq ks :right)
           (cursor-right e))
          ((and (stringp text)
                (zerop (logand state (logior 4 8))))
           (insert-character e (char text 0)))
          (t
           (format t "kc=~A -> ks=~A text=~A~%" kc ks text)))))

(defmethod on-key-release :before ((e entry) params))
