;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-base)

;;; Generic poll-based event loop with fd, timer and idle sources

(defclass fd-source ()
  ((fd :initarg :fd :accessor fd-source-fd)
   (events :initform '(:in) :initarg :events)))

(defmethod get-fd-event ((fd-src fd-source))
  (with-slots (fd events) fd-src
    (cons fd events)))

(defmethod handle-input ((fd-src fd-source))
  "Handle fd input event; base method to be overridden.
Return nil to keep event source; else remove it."
  nil)

(defmethod handle-close ((fd-src fd-source))
  "Handle fd close event; base method to be overridden."
  nil)

(defclass fd-lambda (fd-source)
  ((input-fn :initarg :input-fn)
   (close-fn :initarg :close-fn :initform nil)))

(defmethod handle-input ((fd-fn fd-lambda))
  (with-slots (input-fn) fd-fn
    (funcall input-fn)))

(defmethod handle-close ((fd-fn fd-lambda))
  (with-slots (close-fn) fd-fn
    (when close-fn
      (funcall close-fn))))

(defclass timer-source ()
  ((deadline :initarg :deadline :accessor timer-source-deadline)
   (priority :initarg :priority :initform most-positive-fixnum)))

(defmethod handle-timer ((timer-src timer-source))
  "Handle timer event; base method to be overridden.
Return updated deadline for next invocation, or nil to remove timer source."
  nil)

(defun timer-source-cmp (left right)
  "Timer sources are sorted primarily in ascending deadline order; sources
with identical deadlines are sorted in priority order (lowest value first)."
  (with-slots ((ld deadline) (lp priority)) left
    (with-slots ((rd deadline) (rp priority)) right
      (cond ((< ld rd) t)
            ((> ld rd) nil)
            (t (< lp rp))))))

(defclass deferred-source (timer-source)
  ((interval :initarg :interval :accessor deferred-source-interval)))

(defmethod init-deadline ((def-src deferred-source))
  (with-slots (deadline interval) def-src
    (setf deadline (+ (now) interval))))

(defmethod initialize-instance :after ((def-src deferred-source)
                                       &rest args &key)
  (with-slots (interval) def-src
    ;; convert interval from seconds to internal-time-units:
    (setf interval (s->tsdiff interval))))

(defclass deferred-lambda (deferred-source)
  ((fn :initarg :lambda)))

(defmacro make-deferred-lambda ((interval) &body body)
  `(make-instance 'deferred-lambda
                  :interval ,interval
                  :lambda (lambda () ,@body)))

(defmethod handle-timer ((def-fn deferred-lambda))
  (with-slots (fn) def-fn
    (funcall fn))
  nil)

(defun now ()
  (get-internal-real-time))

(defclass periodic-source (timer-source)
  ((deadline :initform (now))
   (interval :initarg :interval)))

(defmethod init-deadline ((pt-src periodic-source))
  (with-slots (deadline interval) pt-src
    (setf deadline (* interval (1+ (truncate (/ (now) interval)))))))

(defmethod next-deadline ((pt-src periodic-source))
  (with-slots (deadline interval) pt-src
    (incf deadline interval)
    (when (< deadline (now))
      (init-deadline pt-src))))

(defmethod initialize-instance :after ((pt-src periodic-source)
                                       &rest args &key)
  (with-slots (interval) pt-src
    ;; convert interval from seconds to internal-time-units:
    (setf interval (s->tsdiff interval))))

(defmethod handle-timer ((pt-src periodic-source))
  (with-slots (deadline interval) pt-src
    (if (on-interval-elapsed pt-src)
        (setf deadline nil)
        (next-deadline pt-src))
    deadline))

(defmethod on-interval-elapsed ((pt-src periodic-source))
  "Handle interval elapsed event; base method to be overridden.
Return nil to keep periodic source; else remove it."
  nil)

(defclass periodic-lambda (periodic-source)
  ((fn :initarg :lambda)))

(defmethod on-interval-elapsed ((periodic-fn periodic-lambda))
  (with-slots (fn) periodic-fn
    (funcall fn)))

(defclass idle-source () ())

(defmethod handle-idle ((idle-src idle-source))
  "Handle idle event; base method to be overridden.
Return nil to keep idle source; else remove it."
  nil)

(defclass idle-lambda (idle-source)
  ((fn :initarg :lambda)))

(defmethod handle-idle ((idle-fn idle-lambda))
  (with-slots (fn) idle-fn
    (funcall fn)))

(defclass event-loop ()
  ((fd-sources :initform nil)
   (timer-sources :initform nil)
   (idle-sources :initform nil)
   (exit-p :initform nil)))

(defmethod add-source ((evl event-loop) (fd-src fd-source))
  (with-slots (fd-sources) evl
    (unless (member fd-src fd-sources)
      (push fd-src fd-sources))))

(defmethod %add-source ((evl event-loop) (timer-src timer-source))
  (with-slots (timer-sources) evl
    (unless (member timer-src timer-sources)
      (setf timer-sources
            (merge 'list (list timer-src) timer-sources #'timer-source-cmp)))))

(defmethod add-source ((evl event-loop) (timer-src timer-source))
  (%add-source evl timer-src))

(defmethod add-source ((evl event-loop) (def-src deferred-source))
  (init-deadline def-src)
  (call-next-method))

(defmethod add-source ((evl event-loop) (pt-src periodic-source))
  (init-deadline pt-src)
  (call-next-method))

(defmethod add-source ((evl event-loop) (idle-src idle-source))
  (with-slots (idle-sources) evl
    (unless (member idle-src idle-sources)
      (push idle-src idle-sources))))

(defmethod remove-source ((evl event-loop) (fd-src fd-source))
  (with-slots (fd-sources) evl
    (setf fd-sources (delete fd-src fd-sources))))

(defmethod remove-source ((evl event-loop) (timer-src timer-source))
  (with-slots (timer-sources) evl
    (setf timer-sources (delete timer-src timer-sources))))

(defmethod remove-source ((evl event-loop) (idle-src idle-source))
  (with-slots (idle-sources) evl
    (setf idle-sources (delete idle-src idle-sources))))

(defmethod clear-sources ((evl event-loop))
  (with-slots (fd-sources timer-sources idle-sources) evl
    (setf fd-sources nil
          timer-sources nil
          idle-sources nil)))

(defmethod next-deadline ((evl event-loop))
  (with-slots (timer-sources) evl
    (if timer-sources
        (timer-source-deadline (car timer-sources))
        most-positive-fixnum)))

(defmethod exit-loop ((evl event-loop))
  (with-slots (exit-p) evl
    (setf exit-p t)))

(defun tsdiff->s (tsdiff)
  (/ tsdiff internal-time-units-per-second))

(defun tsdiff->ms (tsdiff)
  (* 1000 (tsdiff->s tsdiff)))

(defun s->tsdiff (seconds)
  (* seconds internal-time-units-per-second))

(defmethod run-loop ((evl event-loop))
  (with-slots (fd-sources timer-sources idle-sources exit-p) evl
    (loop until exit-p do
      (let* ((timeout-ms (if idle-sources 0 1000)))

        (when (and timer-sources (not idle-sources))
          (let ((now-ts (now))
                (dl (next-deadline evl)))
            (setf timeout-ms
                  (if (<= dl now-ts)
                      0
                      (truncate (tsdiff->ms (- dl now-ts)))))))

        (let* ((fd-evts (mapcar #'get-fd-event fd-sources))
               (fd-revts (posix:poll fd-evts timeout-ms)))
          (loop for (fd . revts) in fd-revts do
            (let ((fd-src (find fd fd-sources :key #'fd-source-fd)))
              (cond ((null fd-src)
                     ;; Source removed - do nothing
                     )
                    ((or (member :error revts) (member :hup revts)
                         (member :invalid revts))
                     (handle-close fd-src)
                     (remove-source evl fd-src))
                    ((member :in revts)
                     (when (handle-input fd-src)
                       (handle-close fd-src)
                       (remove-source evl fd-src)))
                    (t
                     (error "fd=~A: unhandled revts=~A~%" fd revts))))))

        (loop while (<= (next-deadline evl) (now)) do
          (let* ((timer-src (pop timer-sources))
                 (new-dl (handle-timer timer-src)))
            (when new-dl
              (setf (timer-source-deadline timer-src) new-dl)
              (%add-source evl timer-src))))

        ;; N.B.: handlers may add or remove idle sources, so iterate on a copy.
        (dolist (idle-src (copy-list idle-sources))
          (when (and (member idle-src idle-sources)
                     (handle-idle idle-src))
            (remove-source evl idle-src)))))

    (setf exit-p nil)))
