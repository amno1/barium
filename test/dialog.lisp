;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-dialog ()
  (with-objects
      (fc-dialog)
      ((win window :width 500 :height 300 :title "dialog | Barium test")
       (btn button :parent win :x 20 :y 20 :text "Open message dialog")
       (btn2 button :parent win :x 20 :y 60 :text "Open file chooser dialog")
       (btn3 button :parent win :x 20 :y 100
                    :text "Open file chooser with :freeform-entry t"))

    (with-signal btn :clicked
      (message-dialog win
                      :title "Gentle Reminder"
                      :close-caption "Understood"
                      :width 600 :height 250
                      ;; All remaining keyword arguments are passed to the textview:
                      :background #xffffff :padding 15
                      :wrap :word
                      ;; N.B.: wrap causes textview to assume whatever width
                      ;; it is assigned as its base size; when using wrap
                      ;; always specify width and height as well!
                      :text "1. A robot may not injure a human being or, through inaction, allow a human being to come to harm.

2. A robot must obey the orders given it by human beings except where such orders would conflict with the First Law.

3. A robot must protect its own existence as long as such protection does not conflict with the First or Second Law.

(Handbook of Robotics, 56th Edition, 2058 A.D.)"))

    (with-signal btn2 :clicked
      (singleton-window
       fc-dialog
       (file-chooser-dialog win "Select your favourite file"
                            :filters `(("Plain text (*.txt)" . ".*\\.txt")
                                       ("PDF documents (*.pdf)" . ".*\\.pdf")
                                       ("PNG images (*.png)" . ".*\\.png")
                                       ("Emacs backups (*~)" . ".*~")))))

    (with-event (win ba:file-chooser-closed-event (selected-path))
      (setf fc-dialog nil)
      (format t "~&File chooser closed, selected path: ~S~%" selected-path))

    (with-signal btn3 :clicked
      (singleton-window
       fc-dialog
       (file-chooser-dialog win "Select your favourite file"
                            :filters `(("Plain text (*.txt)" . ".*\\.txt")
                                       ("PDF documents (*.pdf)" . ".*\\.pdf")
                                       ("PNG images (*.png)" . ".*\\.png")
                                       ("Emacs backups (*~)" . ".*~"))
                            :freeform-entry t)))

    (show win)))
