;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(defun trace-evt (win evt)
  (format t "~&evt on ~A:~%   ~A~%" win evt))

(defmacro define-barium-test (name (&rest args) &body body)
  (let ((body-name (intern (format nil "~s-BODY" name))))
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
   (make-pathname :directory '(:relative "test")
                  :name image-name :type "png")
   (asdf:system-source-directory :barium-test)))
