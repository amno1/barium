;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-base.ext)

(defparameter *barium-ext-dir*
  (merge-pathnames (make-pathname :directory '(:relative "ext"))
                   (asdf:system-source-directory :barium-base)))
(pushnew *barium-ext-dir* *foreign-library-directories* :test #'equal)

(define-foreign-library barium-ext
  (:unix (:or "libbarium-ext.so"))
  (t (:default "libbarium-ext")))
(use-foreign-library barium-ext)

(defstruct procinfo
  pid fd-in fd-out fd-err exit-code
  ;; streams on the fds, created on demand by procinfo-std*-stream
  in-stream out-stream err-stream)

(defun procinfo-stream (procinfo stream-slot fd-slot direction element-type)
  (or (slot-value procinfo stream-slot)
      (let ((fd (slot-value procinfo fd-slot)))
        (when fd
          (setf (slot-value procinfo stream-slot)
                (make-fd-stream fd direction t :element-type element-type))))))

(defun procinfo-stdin-stream (procinfo &key (element-type 'character))
  "Return an output stream writing to the stdin of the child process,
creating it on first use."
  (procinfo-stream procinfo 'in-stream 'fd-in :output element-type))

(defun procinfo-stdout-stream (procinfo &key (element-type 'character))
  "Return an input stream reading the stdout of the child process,
creating it on first use."
  (procinfo-stream procinfo 'out-stream 'fd-out :input element-type))

(defun procinfo-stderr-stream (procinfo &key (element-type 'character))
  "Return an input stream reading the stderr of the child process,
creating it on first use."
  (procinfo-stream procinfo 'err-stream 'fd-err :input element-type))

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

(defun close-process (procinfo &key terminate wait)
  "Close the parent's ends of the pipes to the child process: the streams
obtained via procinfo-std*-stream, or else the raw fds. Calling it again is
harmless. If `terminate' is true, terminate the child (via SIGKILL if it is
:kill, else SIGTERM) if it is still running, and wait for it to exit. If
`wait' is true, wait for the child to exit. Otherwise, only reap the child if
it has already exited. Return the exit code (wait status) of the child, or
nil if it is still running."
  (with-slots (fd-in fd-out fd-err in-stream out-stream err-stream) procinfo
    (flet ((close-end (stream fd)
             (cond (stream
                    ;; N.B.: flushing output to a child that has exited fails
                    (handler-case (close stream)
                      (stream-error () (close stream :abort t))))
                   (fd
                    (posix:close-fd fd)))))
      (close-end in-stream fd-in)
      (close-end out-stream fd-out)
      (close-end err-stream fd-err))
    (setf fd-in nil fd-out nil fd-err nil
          in-stream nil out-stream nil err-stream nil))
  (when (and terminate (process-alive-p procinfo))
    (terminate-process procinfo (eq terminate :kill)))
  (if (or terminate wait)
      (wait-process procinfo)
      (unless (process-alive-p procinfo)
        (procinfo-exit-code procinfo))))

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

(defmacro with-shell ((var args &key terminate (wait t)) &body body)
  "Start a child process running `args' (see shell), and execute `body' with
`var' bound to its procinfo. On leaving `body', close-process is called with
the given `terminate' and `wait' arguments (the latter defaults to t, i.e.,
wait for the child to exit)."
  `(let ((,var (shell ,args)))
     (unwind-protect (progn ,@body)
       (close-process ,var :terminate ,terminate :wait ,wait))))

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
