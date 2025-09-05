;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-dialog ()
  (with-objects
      (fc-dialog)
      ((win window :width 500 :height 300 :title "dialog | Barium test")
       (btn button :parent win :x 20 :y 20 :text "Open file chooser dialog")
       (btn2 button :parent win :x 20 :y 60 :text "Open file chooser with :freeform-entry t")
       )

    (with-signal btn :clicked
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

    (with-signal btn2 :clicked
      (singleton-window
       fc-dialog
       (file-chooser-dialog win "Select your favourite file"
                            :filters `(("Plain text (*.txt)" . ".*\\.txt")
                                       ("PDF documents (*.pdf)" . ".*\\.pdf")
                                       ("PNG images (*.png)" . ".*\\.png")
                                       ("Emacs backups (*~)" . ".*~"))
                            :freeform-entry t)))


    (show win)))
