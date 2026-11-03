;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(defpackage :barium-base.posix
  (:use #:cl #:cffi)
  (:export
   #:+errno+ #:strerror
   #:poll
   #:setlocale #:LC_ALL #:LC_CTYPE
   #:getenv
   #:nl-langinfo #+linux #:CODESET
   #:close-fd
   #:waitpid #:WNOHANG
   #:kill #:SIGKILL #:SIGTERM))

(defpackage :barium-base.ext
  (:use #:cl #:cffi)
  (:local-nicknames (:posix :barium-base.posix))
  (:export
   #:procinfo
   #:procinfo-pid #:procinfo-exit-code
   #:procinfo-stdin-stream #:procinfo-stdout-stream #:procinfo-stderr-stream
   #:close-process #:with-shell
   #:procinfo-fd-in #:procinfo-fd-out #:procinfo-fd-err
   #:wait-process #:process-alive-p
   #:terminate-process
   #:shell
   #:make-fd-stream))

(defpackage :barium-base
  (:use #:cl)
  (:local-nicknames (:posix :barium-base.posix)
                    (:cg.pathnames :com.gigamonkeys.pathnames))
  (:export
   ;; Utility macros & functions
   #:instance-of
   #:reader-fn
   #:with-objects
   #:with-multi-accessors
   #:clamp
   #:count-event
   #:print-hash-table
   ;; String & list utilities
   #:strtok #:strjoin #:str-escape
   #:str-ends-with?
   #:remove-indices
   #:remove-nth
   #:insert-nth
   #:insert-after
   #:merge-plists
   ;; Pathname utilities
   #:parent-dir #:expand-dir
   #:directory-p #:pathname-get-last
   #:xdg-config-home
   ;; Generic event loop
   #:event-loop #:run-loop #:exit-loop
   #:fd-source #:fd-source-fd #:fd-lambda
   #:timer-source #:timer-source-deadline
   #:deferred-source #:deferred-source-interval #:init-deadline
   #:deferred-lambda #:make-deferred-lambda
   #:periodic-source #:periodic-lambda
   #:idle-source #:idle-lambda
   #:handle-input #:handle-close #:handle-timer #:handle-idle
   #:on-interval-elapsed
   #:add-source #:remove-source #:clear-sources
   #:now #:s->tsdiff #:tsdiff->s #:tsdiff->ms))
