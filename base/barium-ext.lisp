;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-base.ext)

(defconstant *barium-ext-dir*
  (merge-pathnames (make-pathname :directory '(:relative "ext"))
                   (asdf:system-source-directory :barium)))
(pushnew *barium-ext-dir* *foreign-library-directories* :test #'equal)

(define-foreign-library barium-ext
  (:unix (:or "libbarium-ext.so"))
  (t (:default "libbarium-ext")))
(use-foreign-library barium-ext)

(defstruct procinfo
  pid fd-in fd-out fd-err exit-code)

(defun wait-process (procinfo)
  (with-slots (pid exit-code) procinfo
    (unless exit-code
      (setf exit-code (cdr (posix:waitpid pid))))
    exit-code))

(defun process-alive-p (procinfo)
  (with-slots (pid exit-code) procinfo
    (unless exit-code
      (let* ((rval (posix:waitpid pid posix:WNOHANG)))
        (if (= (car rval) 0)
            t
            (progn
              (setf exit-code (cdr rval))
              nil))))))

(defun terminate-process (procinfo &optional urgent)
  (with-slots (pid exit-code) procinfo
    (unless exit-code
      (posix:kill pid (if urgent posix:SIGKILL posix:SIGTERM)))))

(defcstruct %procinfo
  (pid :long)
  (fd-in :int)
  (fd-out :int)
  (fd-err :int))

(defcfun ("shell" %shell) :int
  (args :pointer)
  (procinfo (:pointer (:struct %procinfo))))

(defun shell (args)
  (let ((nargs (length args)))
    (with-foreign-object (arr :pointer (1+ nargs))
      (dotimes (i (1+ nargs))
        (setf (mem-aref arr :pointer i) (null-pointer)))
      (unwind-protect
           (progn
             (loop for a in args
                   for i = 0 then (1+ i) do
                     (setf (mem-aref arr :pointer i) (foreign-string-alloc a)))
             (with-foreign-object (pinfo '(:struct %procinfo))
               (if (= (%shell arr pinfo) 0)
                   (with-foreign-slots ((pid fd-in fd-out fd-err) pinfo
                                        (:struct %procinfo))
                     (make-procinfo :pid pid :fd-in fd-in :fd-out fd-out
                                    :fd-err fd-err))
                   (error "shell: abnormal return"))))
        (dotimes (i nargs)
          (foreign-string-free (mem-aref arr :pointer i)))))))

(defun make-fd-stream (fd &key input output (element-type 'character)
                            (buffering :none))
  #+ccl
  (ccl::make-fd-stream
   fd :direction (cond (input :input)
                       (output :output)
                       (t (error "No direction for fd-stream")))
      :element-type element-type)
  #+clisp
  (ext:make-stream
   fd :direction (cond (input :input)
                       (output :output)
                       (t (error "No direction for fd-stream")))
      :element-type element-type)
  #+cmu
  (system:make-fd-stream
   fd :input input :output output
      :buffering buffering :element-type element-type)
  #+sbcl
  (sb-sys:make-fd-stream
   fd :input input :output output
      :buffering buffering :element-type element-type)
  #-(or ccl clisp cmu sbcl)
  (error "make-fd-stream: missing implementation - patches welcome!"))
