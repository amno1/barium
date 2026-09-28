;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(defun trace-evt (win evt)
  (format t "~&evt on ~A:~%   ~A~%" win evt))

(defmacro define-barium-test (name (&rest args) &body body)
  (let ((body-name (intern (format nil "~A-BODY" (symbol-name name)))))
    `(progn
       (defun ,body-name (,@args)
         (macrolet ((exit-the-loop () nil))
           (let ((*exit-on-close-p* nil))
             ,@body)))
       (defun ,name (,@args)
         (macrolet ((exit-the-loop () `(exit-loop)))
           (with-barium ()
             ,@body
             (event-loop)))))))

(setf *print-circle* t)

(defun test-image-path (image-name)
  (merge-pathnames
   (make-pathname :directory '(:relative "test" "images")
                  :name image-name :type "png")
   (asdf:system-source-directory :barium-test)))

(defvar *words*
  (list
   "advantage" "aggregate" "architecture" "assessment" "asset" "ball park"
   "bandwidth" "benchmark" "best in class" "best practice" "braindump" "brand"
   "business opportunity" "call to action" "center of excellence" "challenges"
   "communication" "compelling" "conversation" "core competency" "cost"
   "critical path" "customer service" "data mining" "deep dive" "deliverable"
   "diversity" "drop the ball" "dynamic" "ETA" "emerging" "ecosystem" "engage"
   "execute" "experience" "fault tolerant" "flagship" "game plan" "go to market"
   "growth" "hardball" "high-level" "in a nutshell" "innovative" "integration"
   "leadership" "level playing field" "leverage" "market leader" "metadata"
   "metrics" "milestone" "mindset" "networking" "niche" "objectives"
   "on the same page" "open source" "outcome" "outsource" "paradigm"
   "perspective" "proactive" "promotion" "prototype" "ROI" "reactivation"
   "run it up the flagpole" "scope" "seamless" "segment" "service oriented"
   "strategy" "streamline" "sustainable" "tailwinds" "team" "transformation"
   "vice president" "vision" "workflow" "wow factor"))

(defun random-word ()
  (nth (random (length *words*)) *words*))

(defun random-color ()
  (random #x1000000))
