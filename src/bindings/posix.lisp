;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:posix)

(defcenum (errno :int)
  (:success 0)
  :eperm :enoent :esrch :eintr :eio :enxio :e2big :enoexec :ebadf :echild
  :eagain :enomem :eacces :efault :enotblk :ebusy :eexist :exdev :enodev
  :enotdir :eisdir :einval :enfile :emfile :enotty :etxtbsy :efbig :enospc
  :espipe :erofs :emlink :epipe :edom :erange)

(defcvar ("errno" +errno+ :read-only t) errno)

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
           (cond
             ((or (eq +errno+ :eintr) (eq +errno+ :eagain))
              ;; do nothing, will retry
              )
             (t
              (error "poll: error ~A (~A)" +errno+
                     (strerror (foreign-enum-value 'errno +errno+))))))
          ((> rv 0)
           (loop for i from 0 below nfds
                 while (> rv 0)
                 as pfd = (mem-aptr fds-ptr '(:struct pollfd) i)
                 do (with-foreign-slots ((fd events revents) pfd (:struct pollfd))
                      (when revents
                        (push (cons fd revents) outfds)
                        (decf rv))))))
        outfds))))

(defcfun ("setlocale" %setlocale) (:pointer :char)
  (category :int)
  (locale :pointer))

(defconstant LC_ALL 0)

(defun setlocale (category locale)
  (with-foreign-string (loc locale)
    (foreign-string-to-lisp (%setlocale category loc))))

;; Source: https://cl-cookbook.sourceforge.net/os.html
(defun getenv (name &optional default)
  #+CMU
  (let ((x (assoc name ext:*environment-list*
                  :test #'string=)))
    (if x (cdr x) default))
  #-CMU
  (or
   #+Allegro (sys:getenv name)
   #+CLISP (ext:getenv name)
   #+ECL (si:getenv name)
   #+SBCL (sb-unix::posix-getenv name)
   #+LISPWORKS (lispworks:environment-variable name)
   default))
