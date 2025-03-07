;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass textview (label hscrollable vscrollable)
  ((wrap :initarg :wrap :accessor textview-wrap)
   ;; internal state variables:
   rh ascent lines))

(defmethod initialize-instance :around
    ((tv textview)
     &rest args
     &key (text "textview") (wrap :word)
       event-flags)

  (let ((evf (union event-flags '(:enter-window-mask
                                  :leave-window-mask
                                  :focus-change-mask))))
    (setf (getf args :text) text
          (getf args :wrap) wrap
          (getf args :event-flags) evf)
    (apply #'call-next-method tv args)))

(defmethod initialize-instance :after
    ((tv textview)
     &key)
  (update-base-size tv))

;; N.B.: this method keeps cached state derived from `text' and `wrap' up-to-date.
;; It *must* be called as the first thing after any of these change!
(defmethod update-state ((tv textview))
  (with-slots (font text wrap width (p padding) rh ascent lines) tv
    (with-cairo (cr tv)
      (select-font cr font)
      (let ((fex (cairo:font-extents cr))
            (hard-lines (strtok text #\Newline)))

        ;; set/update cached state
        (setf rh (cairo:font-extents-height fex)
              ascent (cairo:font-extents-ascent fex)
              lines (wrap-lines cr (- width (* 2 p)) wrap hard-lines))

        ;; set base-height and base-width
        (ecase wrap
          (:none
           (let ((num-lines (length hard-lines))
                 (maxw (apply #'max
                              (cons 0 (mapcar
                                       #'(lambda (line)
                                           (cairo:text-extents-x-advance
                                            (cairo:text-extents cr line)))
                                       hard-lines)))))
             (setf (base-width tv) (truncate (+ (* 2 p) maxw))
                   (base-height tv) (truncate (+ (* 2 p) (* rh num-lines))))))
          ((:word :char)
           (let* ((lines (wrap-lines cr (- width (* 2 p)) wrap hard-lines))
                  (num-lines (length lines)))
             (setf (base-width tv) width
                   (base-height tv) (truncate (+ (* 2 p) (* rh num-lines)))))))))))

(defmethod update-scroll ((tv textview))
  (with-slots (width height x-align y-align) tv
    ;; set x-scroll based on x-align
    (set-x-scroll
     tv (ecase x-align
          (:left 0)
          ((:center :middle) (truncate (/ (- (base-width tv) width) 2)))
          (:right (truncate (- (base-width tv) width)))))
    (emit tv :x-scroll-changed)

    ;; set y-scroll based on y-align
    (set-y-scroll
     tv (ecase y-align
          (:top 0)
          ((:center :middle) (truncate (/ (- (base-height tv) height) 2)))
          (:bottom (truncate (- (base-height tv) height)))))
    (emit tv :y-scroll-changed)))

(defmethod update-base-size ((tv textview))
  (update-state tv)
  (update-scroll tv)
  (redraw tv))

(defmethod (setf textview-wrap) (new-wrap (tv textview))
  (setf (slot-value tv 'wrap) new-wrap)
  (update-base-size tv))

(defmethod set-wrap ((tv textview) wrap)
  (setf (textview-wrap tv) wrap))

(defmethod on-event :before ((tv textview) (e resize-event))
  (update-state tv)
  (update-scroll tv))

(defmethod draw ((tv textview))
  (with-slots (font text color base-width x-align padding x-scroll y-scroll
               rh ascent lines) tv
    (with-cairo (cr tv)
      ;; Clear background
      (set-source-rgb cr (widget-background tv))
      (cairo:paint cr)

      ;; Apply scroll offsets
      (cairo:translate cr (- x-scroll) (- y-scroll))

      ;; Render text
      (select-font cr font)
      (set-source-rgb cr color)
      (layout-text cr 0 0 base-width padding x-align
                   rh ascent lines))))

(defmethod set-x-scroll :after ((tv textview) x-scroll)
  (redraw tv))
(defmethod set-y-scroll :after ((tv textview) y-scroll)
  (redraw tv))
