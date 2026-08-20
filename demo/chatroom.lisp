;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package :barium-demo)

(defun get-socket-fd (socket)
  #+ccl (ccl:socket-os-fd (usocket:socket socket))
  #+sbcl (sb-bsd-sockets:socket-file-descriptor (usocket:socket socket))
  #-(or ccl sbcl)
  (error "get-socket-fd: missing implementation - patches welcome!"))

(defun peer-name (socket)
  (let ((a (usocket:get-peer-address socket)))
    (format nil "~D.~D.~D.~D:~D"
            (aref a 0) (aref a 1) (aref a 2) (aref a 3)
            (usocket:get-peer-port socket))))

(defun trim-ws (str)
  (string-trim '(#\Space #\Tab #\Newline #\Return) str))

(defclass client ()
  ((stream :initarg :stream :accessor client-stream)
   (socket :initarg :socket)
   (source :initarg :source)
   (handle :initform nil)))

(defmethod destroy ((cli client))
  (with-slots (source socket) cli
    (ba:remove-event-source source)
    (usocket:socket-close socket)))

(defun chatroom (&key (host "0.0.0.0") (port 1234))
  (ba:with-barium ()
    (ba:with-objects
        ((listen-sock (usocket:socket-listen host port :reuseaddress t))
         clients)
        ((win ba:window :title "Chatroom")
         (sb ba:scrollbox :parent win :hscroll :auto :vscroll :auto)
         (tv ba:textview :parent sb :text "" :y-align :bottom
                         :font (ba:make-font :family "Liberation Mono" :size 16))
         (close ba:button :parent win :text "Close"))

      (ba:grid-col-configure win 1 :weight 1 :min-size 600)
      (ba:grid-row-configure win 1 :weight 1 :margin 6 :min-size 400)
      (ba:grid-pack win :columns 1 sb (close :margin 6))

      (labels
          ((display-append (s)
             (ba:set-text tv (format nil "~A~A" (ba:get-text tv) s)))
           (greet (client buf)
             (with-slots (handle stream) client
               (setf handle (trim-ws buf))
               (display-append (format nil "*** ~A entered the room~%" handle))
               (format stream "Welcome ~A, you are in the room now.~%" handle)
               (finish-output stream)))
           (broadcast (orig-client msg)
             (display-append msg)
             (loop for cli in clients do
               (unless (eq cli orig-client)
                 (write-string msg (client-stream cli))
                 (finish-output (client-stream cli)))))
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
                   (let* ((cli (find stream clients :key #'client-stream)))
                     (with-slots (handle) cli
                       (if handle
                           (broadcast cli (format nil "~A> ~A" handle buf))
                           (greet cli buf)))))
                 (= (length buf) 0)))) ; read 0 bytes - got EOF, remove source
           (closed-stream (stream)
             (lambda ()
               (let* ((cli (find stream clients :key #'client-stream)))
                 (with-slots (socket handle) cli
                   (when handle
                     (format t "Disconnected: ~A~%" (peer-name socket))
                     (display-append (format nil "*** ~A left the room~%" handle))))
                 (destroy cli)
                 (setf clients (delete cli clients)))))
           (accept-client ()
             (ba:with-objects
                 ((conn-sock (usocket:socket-accept
                              listen-sock :element-type 'character))
                  (s (usocket:socket-stream conn-sock)))
                 ((fd-src base:fd-lambda :fd (get-socket-fd conn-sock)
                                         :input-fn (read-stream s)
                                         :close-fn (closed-stream s))
                  (client client :source fd-src :socket conn-sock :stream s))

               (format t "Accepted: ~A~%" (peer-name conn-sock))
               (ba:add-event-source fd-src)
               (push client clients)

               (format s "Your handle: ")
               (finish-output s)
               nil)))

        (ba:with-objects ()
            ((listen-fd-src base:fd-lambda :fd (get-socket-fd listen-sock)
                                           :input-fn #'accept-client))
          (ba:add-event-source listen-fd-src)

          (ba:with-event (win ba:close-event ())
            (ba:remove-event-source listen-fd-src)
            (usocket:socket-close listen-sock)
            (loop for cli in clients do
              (destroy cli))))

        (ba:with-signal close :clicked
          (ba:close-window win))

        (display-append (format nil "Chatroom open, listening at ~A:~A~%"
                                host port)))
      (ba:show win)
      (ba:event-loop))))
