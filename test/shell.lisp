;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

;; Note: this is *not* meant to be a functional terminal app!
;; Rather, it is here to demonstrate I/O on file descriptors
;; talking to an inferior process, multiplexed with the Barium
;; main event loop processing the GUI.

(define-barium-test test-shell ()
  (with-objects
      ((procinfo (ba-ext:shell (list "/bin/sh" "-e")))
       (fd-in (ba-ext:procinfo-fd-in procinfo))
       (fd-out (ba-ext:procinfo-fd-out procinfo))
       (fd-err (ba-ext:procinfo-fd-err procinfo))
       (in (ba-ext:make-fd-stream fd-in :output t))
       (out (ba-ext:make-fd-stream fd-out :input t))
       (err (ba-ext:make-fd-stream fd-err :input t))
       hungup)
      ((win window :title "shell | Barium test")
       (sb scrollbox :parent win :vscroll :auto)
       (tv textview :parent sb :wrap :none :text "" :y-align :bottom
                    :font (make-font :family "Liberation Mono" :size 16))
       (entry entry :parent win))

    (grid-col-configure win 1 :weight 1 :min-size 600)
    (grid-row-configure win 1 :weight 1 :margin 6 :min-size 400)
    (grid-pack win :columns 1 sb (entry :margin 6))

    (labels
        ((display-append (s)
           (set-text tv (format nil "~A~A" (get-text tv) s)))
         (display-append-cmd (cmd)
           (display-append (format nil "# ~A~%" cmd)))
         (read-stream (stream)
           (lambda ()
             (let ((buf (make-array 0 :element-type 'character
                                      :fill-pointer 0 :adjustable t)))
               ;; N.B.: certain implementations will signal some kind of EOF
               ;; condition on READ-CHAR instead of LISTEN returning nil,
               ;; hence the handler-case:
               (handler-case
                   (loop while (listen stream) do
                     (vector-push-extend (read-char stream) buf))
                 (error () nil))
               (when (< 0 (length buf))
                 (display-append buf))
               (= (length buf) 0)))) ; read 0 bytes - we got EOF, remove source
         (send-command (cmd)
           (unless hungup
             (write-line cmd in)
             (finish-output in)
             (display-append-cmd cmd)))
         (closed-stream (label)
           (lambda ()
             (setf hungup t)
             (when (widget-xwin tv) ; avoid crash if after close-window
               (display-append (format nil "<<shell closed its ~A>>" label))
               (display-append #\Newline)))))
      (with-objects ()
          ((fd-out-src base:fd-lambda :fd fd-out
                                      :input-fn (read-stream out)
                                      :close-fn (closed-stream "stdout"))
           (fd-err-src base:fd-lambda :fd fd-err
                                      :input-fn (read-stream err)
                                      :close-fn (closed-stream "stderr")))

        (add-event-source fd-out-src)
        (add-event-source fd-err-src)
        (display-append (format nil "procinfo: ~S~%~%" procinfo))
        (send-command "pwd")

        (with-signal entry :value-entered
          (when (< 0 (length (get-text entry)))
            (send-command (get-text entry))
            (set-text entry "")))

        (with-event (win close-event ())
          (when (ba-ext:process-alive-p procinfo)
            (ba-ext:terminate-process procinfo)
            (ba-ext:wait-process procinfo)))))

    (show win)))
