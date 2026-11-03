;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-base.posix)

(defcenum (errno-enum :int)
  (:success 0)
  :eperm :enoent :esrch :eintr :eio :enxio :e2big :enoexec :ebadf :echild
  :eagain :enomem :eacces :efault :enotblk :ebusy :eexist :exdev :enodev
  :enotdir :eisdir :einval :enfile :emfile :enotty :etxtbsy :efbig :enospc
  :espipe :erofs :emlink :epipe :edom :erange)

(defcfun ("barium_portable_errno" %errno) errno-enum)

(define-symbol-macro errno (%errno))

(defcfun ("strerror" %strerror) :pointer
  (errnum :int))

(defun strerror (errnum)
  (foreign-string-to-lisp (%strerror errnum)))

(defbitfield (poll-events-mask :short)
  (:in       #x0001)
  (:pri      #x0002)
  (:out      #x0004)
  (:error    #x0008)
  (:hup      #x0010)
  (:invalid  #x0020))

(defcstruct pollfd
  (fd :int)
  (events poll-events-mask)
  (revents poll-events-mask))

(defcfun ("poll" %poll) :int
  (fds (:pointer (:struct pollfd)))
  (nfds :unsigned-long)
  (timeout :int))

(defun raise-error (s)
  (error "~A: error ~A (~A)" s errno
         (strerror (foreign-enum-value 'errno-enum errno))))

(defun poll (fd-evts timeout)
  (let ((nfds (length fd-evts)))
    (with-foreign-object (fds-ptr '(:struct pollfd) nfds)
      (loop for i from 0 below nfds
            for (fd-val . evts) in fd-evts
            as pfd = (mem-aptr fds-ptr '(:struct pollfd) i)
            do (with-foreign-slots ((fd events) pfd (:struct pollfd))
                 (setf fd fd-val)
                 (setf events evts)))
      (let ((rv (%poll fds-ptr nfds timeout))
            (outfds))
        (cond
          ((= rv -1)
           (unless (or (eq errno :eintr) (eq errno :eagain))
             (raise-error "poll")))
          ((> rv 0)
           (loop for i from 0 below nfds
                 while (> rv 0)
                 as pfd = (mem-aptr fds-ptr '(:struct pollfd) i)
                 do (with-foreign-slots ((fd events revents) pfd (:struct pollfd))
                      (when revents
                        (push (cons fd revents) outfds)
                        (decf rv))))))
        outfds))))

;; N.B.: the values of the locale categories differ between C libraries:
;; these are for glibc and musl (Linux), and the BSDs including macOS.
(defconstant LC_CTYPE #+linux 0 #-linux 2)
(defconstant LC_ALL #+linux 6 #-linux 0)

(defcfun ("setlocale" setlocale) :string
  (category :int)
  (locale :string))

(defcfun ("getenv" getenv) :string
  (name :string))

#+linux (defconstant CODESET 14)

(defcfun ("nl_langinfo" nl-langinfo) :string
  (item :int))

(defcfun ("close" %close) :int
  (fd :int))

(defun close-fd (fd)
  (when (= (%close fd) -1)
    (raise-error "close")))

(defcfun ("waitpid" %waitpid) :long
  (pid :long)
  (wstatus (:pointer :int))
  (options :int))

(defconstant WNOHANG 1)

(defun waitpid (pid &optional (options 0))
  (with-foreign-object (ws :int)
    (setf (mem-ref ws :int) 0)
    (let ((rv (%waitpid pid ws options)))
      (unless (or (= rv pid) (= rv 0))
        (raise-error "waitpid"))
      (cons rv (mem-ref ws :int)))))

(defcfun ("kill" %kill) :int
  (pid :long)
  (sig :int))

(defconstant SIGKILL 9)
(defconstant SIGTERM 15)

(defun kill (pid sig)
  (when (= (%kill pid sig) -1)
    (raise-error "kill")))
