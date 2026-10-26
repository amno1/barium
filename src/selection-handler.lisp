;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; Currently acquired selections, scoped to current Barium context
(defvar *selections-acquired* nil)

;; Seconds to wait for the requestor of an outbound INCR transfer to make
;; progress, before the transfer is abandoned.
(defvar *selection-incr-timeout* 5)

;; The selection-handler class provides methods to deal with X selections.
;; Widgets that need to interact with selections should inherit from it.
;; N.B.: inheritance from selection-handler must precede inheritance from
;; widget to ensure that the right methods will be called!

(defclass selection-handler ()
  ((chunk-size :initform nil)
   (contexts :initform (make-hash-table))))

(defmethod initialize-instance :after
    ((sh selection-handler)
     &key)

  (let ((max-req-size (xlib:max-request-size *dpy*))
        (ext-max-req-size (xlib:extended-max-request-size *dpy*)))
    (with-slots (chunk-size) sh
      ;; N.B.: div 4 is not a hard-and-fast rule, just for safety...
      (setf chunk-size (truncate (/ (max max-req-size ext-max-req-size) 4))))))

(defmacro with-selection-context ((ctx-var ctx-sym) &body body)
  `(progn
     (unless (gethash ,ctx-sym contexts)
       (setf (gethash ,ctx-sym contexts) (make-selection-context)))
     (symbol-macrolet ((,ctx-var (gethash ,ctx-sym contexts)))
       ,@body)))

(defun empty-selection ()
  (make-array 0 :element-type '(unsigned-byte 8)
                :fill-pointer 0 :adjustable t))

(defstruct selection-context
  ;; general:
  (acquired 0 :type integer) ;; timestamp of acquiry, or zero
  (content (empty-selection) :type (vector (unsigned-byte 8) *))
  (paste-cb (lambda (success-p str) nil) :type function)
  (state :idle :type symbol)
  ;; inbound transfer:
  (incoming (empty-selection) :type (vector (unsigned-byte 8) *))
  ;; outbound transfer:
  (client-win 0 :type integer)    ;; X window id
  (client-prop 0 :type integer)   ;; X atom
  (client-target 0 :type integer) ;; X atom
  (client-pos 0 :type integer)
  (incr-timer nil))

(defmethod on-event :before ((sh selection-handler) (e destroy-notify-event))
  (loop
    for k being the hash-keys in *selections-acquired* using (hash-value v)
    do (when (eq sh v)
         (remhash k *selections-acquired*))))


;; API

(defmethod get-selection ((sh selection-handler) selection callback)
  (with-slots (contexts xwin) sh
    (with-selection-context (ctx selection)
      (with-slots (acquired content incoming paste-cb state) ctx
        (cond
          ((< 0 acquired)
           (funcall callback t (trivial-utf-8:utf-8-bytes-to-string content)))
          ((gethash selection *selections-acquired*)
           (get-selection (gethash selection *selections-acquired*) selection callback))
          (t
           (setf incoming (empty-selection)
                 paste-cb callback
                 state :pending-sel-notify)
           (xlib:convert-selection
            *dpy* (intern-atom selection) (intern-atom :UTF8_STRING)
            (intern-atom :_BARIUM_SELECTION) xwin *last-event-time*)))))))

(defmethod fetch-server-time ((sh selection-handler))
  (with-slots (xwin event-flags) sh
    (let ((selected (member :property-change-mask event-flags)))
      (unless selected
        (add-event-flags sh (list :property-change-mask)))
      (prog1 (xlib:get-server-time *dpy* xwin (intern-atom :_BARIUM_TIMESTAMP)
                                   (intern-atom :INTEGER))
        (unless selected
          (remove-event-flags sh (list :property-change-mask)))))))

(defmethod set-selection ((sh selection-handler) selection str)
  (with-slots (contexts xwin) sh
    (with-selection-context (ctx selection)
      ;; N.B.: selection ownership must not be acquired with CurrentTime;
      ;; obtain a proper timestamp if no event has been received yet.
      (when (= *last-event-time* 0)
        (setf *last-event-time* (fetch-server-time sh)))
      (xlib:set-selection-owner *dpy* (intern-atom selection) xwin
                                *last-event-time*)
      (with-slots (acquired content) ctx
        (if (eql xwin (xlib:get-selection-owner *dpy* (intern-atom selection)))
            (progn
              (let ((current-owner (gethash selection *selections-acquired*)))
                (when (and current-owner (not (eq current-owner sh)))
                  (on-event current-owner
                            (make-selection-clear-event
                             :selection (intern-atom selection)))))
              (setf acquired *last-event-time*
                    content (trivial-utf-8:string-to-utf-8-bytes str)
                    (gethash selection *selections-acquired*) sh))
            (setf acquired 0
                  content (empty-selection)))
        (< 0 acquired)))))

(defmethod copy-selection ((sh selection-handler) destination source)
  (with-slots (contexts xwin) sh
    (with-selection-context (ctx source)
      (with-slots (acquired content) ctx
        (when (< 0 acquired)
          (set-selection sh destination
                         (trivial-utf-8:utf-8-bytes-to-string content)))))))


;; Event handlers

(defmethod arm-incr-timeout ((sh selection-handler) selection)
  (with-slots (contexts) sh
    (with-selection-context (ctx selection)
      (with-slots (incr-timer) ctx
        (when incr-timer
          (remove-event-source incr-timer))
        (setf incr-timer (base:make-deferred-lambda (*selection-incr-timeout*)
                           (abort-outbound-incr sh selection)))
        (add-event-source incr-timer)))))

(defmethod cancel-incr-timeout ((sh selection-handler) selection)
  (with-slots (contexts) sh
    (with-selection-context (ctx selection)
      (with-slots (incr-timer) ctx
        (when incr-timer
          (remove-event-source incr-timer)
          (setf incr-timer nil))))))

(defmethod abort-outbound-incr ((sh selection-handler) selection)
  (with-slots (contexts) sh
    (with-selection-context (ctx selection)
      (with-slots (state client-win incr-timer) ctx
        (setf incr-timer nil)
        (when (eq state :pending-incr-ack)
          (format *error-output*
                  "~&Warning: Abandoning INCR transfer of ~S, requestor timed out.~%"
                  selection)
          ;; N.B.: the requestor window may no longer exist, so do not make
          ;; any X requests on it; just stop dispatching its events to us.
          (forget-foreign-widget client-win)
          (setf state :idle))))))

(defmethod handle-outbound-incr ((sh selection-handler) selection)
  (with-slots (contexts chunk-size) sh
    (with-selection-context (ctx selection)
      (with-slots (content state client-win client-prop client-target client-pos) ctx
        (let ((len (min (- (length content) client-pos) chunk-size)))
          (xlib:change-property *dpy* client-win client-prop client-target
           8 :prop-mode-replace (subseq content client-pos (+ client-pos len)))
          (xlib:flush *dpy*)
          (incf client-pos len)
          (if (= len 0)
              (progn
                (cancel-incr-timeout sh selection)
                (select-input-on-foreign sh client-win nil)
                (setf state :idle))
              (arm-incr-timeout sh selection)))))))

(defmethod handle-inbound-incr ((sh selection-handler) selection)
  (with-slots (contexts xwin) sh
    (with-selection-context (ctx selection)
      (with-slots (incoming state paste-cb) ctx
        (let* ((property (intern-atom :_BARIUM_SELECTION))
               (wp (xlib:get-window-property *dpy* xwin property 0 0 nil 0))
               (bytes (getf wp :bytes-after)))
          (if (= bytes 0)
              (progn
                (xlib:delete-property *dpy* xwin property)
                (funcall paste-cb t (trivial-utf-8:utf-8-bytes-to-string incoming))
                (remove-event-flags sh (list :property-change-mask))
                (setf state :idle
                      incoming (empty-selection)))
              (progn
                (let* ((wp-full (xlib:get-window-property *dpy* xwin property
                                                          0 bytes t 0))
                       (data (getf wp-full :data)))
                  (loop for b across data do
                    (vector-push-extend b incoming))))))))))

(defmethod on-event ((sh selection-handler) (e property-notify-event))
  (with-slots (win atom state) e
    (with-slots (contexts xwin) sh
      (case state
        (:property-delete
         (loop for key being the hash-keys in contexts do
           (with-selection-context (ctx key)
             (with-slots (state client-win client-prop) ctx
               (when (and (eq state :pending-incr-ack)
                          (eql client-win win)
                          (eql client-prop atom))
                 (handle-outbound-incr sh key))))))
        (:property-new-value
         (loop for key being the hash-keys in contexts do
           (with-selection-context (ctx key)
             (with-slots (state) ctx
               (when (and (eq state :reading-incr)
                          (eql xwin win)
                          (eql atom (intern-atom :_BARIUM_SELECTION)))
                 (handle-inbound-incr sh key))))))))))

(defmethod on-event ((sh selection-handler) (e selection-clear-event))
  (with-slots (selection) e
    (remhash (decode-atom selection) *selections-acquired*)
    (with-slots (contexts) sh
      (with-selection-context (ctx (decode-atom selection))
        (with-slots (acquired content) ctx
          (setf acquired 0
                content (empty-selection)))))))

(defmethod on-event ((sh selection-handler) (e selection-notify-event))
  (with-slots (selection target property) e
    (with-slots (xwin contexts) sh
      (with-selection-context (ctx (decode-atom selection))
        (with-slots (paste-cb state) ctx
          (cond
            ((not (equal state :pending-sel-notify))
             (format *error-output*
                     "~&Warning: Ignoring XSelectionEvent in state ~S~%"
                     state))
            ((= property 0)
             (format *error-output*
                     "~&Warning: Conversion to requested target ~S failed.~%"
                     (decode-atom target))
             (setf state :idle)
             (funcall paste-cb nil ""))
            (t
             ;; Find the size and format of the data in property
             (let* ((wp (xlib:get-window-property *dpy* xwin property 0 0 nil 0))
                    (type (decode-atom (getf wp :type)))
                    (bytes (getf wp :bytes-after)))
               (if (eq type :INCR)
                   (progn
                     (xlib:delete-property *dpy* xwin property)
                     (xlib:flush *dpy*)
                     (add-event-flags sh (list :property-change-mask))
                     (setf state :reading-incr))
                   (let* ((wp-full (xlib:get-window-property *dpy* xwin property
                                                             0 bytes t 0))
                          (data (getf wp-full :data))
                          (str (trivial-utf-8:utf-8-bytes-to-string data)))
                     (setf state :idle)
                     (funcall paste-cb t str)))))))))))

(defmethod on-event ((sh selection-handler) (e selection-request-event))
  (with-slots (requestor selection target property) e
    (with-slots (chunk-size contexts) sh
      (with-selection-context (ctx (decode-atom selection))
        (with-slots (acquired content paste-cb state
                     client-win client-prop client-target client-pos) ctx
          (cond
            ((not (equal state :idle))
             (format *error-output*
                     "~&Warning: Ignoring XSelectionRequestEvent in state ~S~%"
                     state))
            ((= acquired 0)
             (format *error-output*
                     "~&Warning: Ignoring selection request for ~S that we do not own.~%"
                     (decode-atom selection)))
            (t
             (setf client-win requestor
                   client-prop property
                   client-pos 0)

             (case (decode-atom target)
               (:TARGETS
                (xlib:change-property
                 *dpy* client-win client-prop (intern-atom :ATOM) 32
                 :prop-mode-replace
                 (vector (intern-atom :TARGETS)
                         (intern-atom :TIMESTAMP)
                         (intern-atom :UTF8_STRING)
                         (intern-atom :|text/plain;charset=utf-8|))))
               (:TIMESTAMP
                (xlib:change-property
                 *dpy* client-win client-prop (intern-atom :INTEGER) 32
                 :prop-mode-replace (vector acquired)))
               ((:UTF8_STRING
                 :|text/plain;charset=utf-8|)
                (cond
                  ((< chunk-size (length content)) ;; Send INCR response
                   (xlib:change-property
                    *dpy* client-win client-prop (intern-atom :INCR) 32
                    :prop-mode-replace #())
                   (select-input-on-foreign sh client-win (list :property-change-mask))
                   (setf state :pending-incr-ack
                         client-target target)
                   (arm-incr-timeout sh (decode-atom selection)))
                  (t ;; Normal response - send all data in one go
                   (xlib:change-property
                    *dpy* client-win client-prop target 8
                    :prop-mode-replace content))))
               (t
                (format *error-output*
                        "~&Unsupported conversion target: ~S~%"
                        (decode-atom target))
                (setf property 0))) ;; property=None -> 'conversion failed'

             (xlib:send-selection-notify *dpy* property requestor selection
                                         target *last-event-time*))))))))
