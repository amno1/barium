;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-window ()
  (with-objects ()
      ((win window :width 615 :height 260 :title "window | Barium test")
       (label label :parent win :x 30 :y 50 :background #xffff80)
       (label2 label :parent win :x 60 :y 100 :width 200
                     :text "Are we there yet?")
       (btn button :parent win :x 30 :y 150 :text "Click me!")
       (img image :source (test-image-path "white-queen"))
       (imgbtn button :parent win :x 280 :y 60 :image img :image-scale 0.3)
       (figbtn button :parent win :x 480 :y 16 :width 25 :height 25
                      :figure :arrow-up)
       (chkbtn checkbutton :parent win :x 390 :y 50
                           :text "Batteries included")
       (chkbtn2 checkbutton :parent win :x 390 :y 85
                            :text "Make it work")
       (chkbtn3 checkbutton :parent win :x 390 :y 120
                            :text "All of the above!"
                            :mark-color #x66cdaa)
       (entry entry :parent win :x 30 :y 200 :width 180)
       (combo combobox :parent win :x 280 :y 200
                       :text "Any colour you like"
                       :items `(("red" . #xff0000) ("green" . #x00ff00)
                                ("blue" . #x0000ff) ("cyan" . #x00ffff)
                                ("yellow" . #xffff00) ("magenta" . #xff00ff)
                                ("black" . #x000000) ("white" . #xffffff))))

    (with-event (win configure-notify-event (width height))
      (trace-evt win configure-notify-event)
      (set-text label (format nil "~Ax~A" width height)))

    (bind win 'key-press-event #'trace-evt)
    (bind win 'key-release-event #'trace-evt)
    (bind win 'button-press-event #'trace-evt)
    (bind win 'button-release-event #'trace-evt)
    (bind win 'enter-notify-event #'trace-evt)
    (bind win 'leave-notify-event #'trace-evt)
    (bind win 'focus-in-event #'trace-evt)
    (bind win 'focus-out-event #'trace-evt)
    (bind btn 'enter-notify-event #'trace-evt)
    (bind btn 'leave-notify-event #'trace-evt)
    (bind btn 'focus-in-event #'trace-evt)
    (bind btn 'focus-out-event #'trace-evt)
    (bind btn 'key-press-event #'trace-evt)
    (bind btn 'key-release-event #'trace-evt)
    (with-signal btn :clicked
      (trace-evt btn :clicked)
      (format t "Text entry contains ~A~%" (get-text entry))
      (set-text btn "Clicked!")
      (set-text label2 "Getting there..."))
    (with-event (btn button-press-event (button))
      (trace-evt btn button-press-event)
      (cond ((= button 2)
             (set-x label 50)
             (set-width label2 220))
            ((= button 3)
             (close-window win))))
    (with-signal (chkbtn chkbtn2 chkbtn3) :toggled
      (format t "~S is now ~A~%" (get-text chkbtn) (get-checked chkbtn)))
    (with-signal (chkbtn3) :toggled
      (set-checked chkbtn (get-checked chkbtn3))
      (set-checked chkbtn2 (get-checked chkbtn3)))
    (with-signal imgbtn :clicked
      (trace-evt imgbtn :clicked))
    (with-signal combo :selection-changed
      (format t "selected=~s selected-item=~s~%"
              (get-selected combo) (get-selected-item combo))
      (set-background imgbtn (cdr (get-selected-item combo))))
    (with-signal combo :value-entered
      (format t "combo: value=~s~%" (get-value combo)))
    (with-signal combo :text-changed
      (format t "combo: text=~s~%" (get-text combo)))
    (bind btn 'button-release-event #'trace-evt)
    (format t "Created: ~A~%" win)
    (show win)))

(define-barium-test test-transient-and-popup-window ()
  (labels
      ((make-popup (pw x y)
         (with-objects
             ((first-release t)
              (bgcolor (random #x1000000)))
             ((popup window :popup-for pw :x x :y y :width 200 :height 200
                            :title "window | Barium test" :background bgcolor
                            :border-width 3 :border-color #xffff00)
              (pbtn button :parent popup :x 30 :y 30 :text "Button in popup")
              (label label :parent popup :x 30 :y 120 :background bgcolor
                           :font (make-font :slant :italic)
                           :text "Right-click me..."))
           (with-signal pbtn :clicked
             (format t "Popup button clicked~%"))
           (with-event (popup button-press-event (button x y))
             (format t "Popup: button press ~A at ~A,~A~%" button x y)
             (cond ((= button 3)
                    (make-popup popup x y))))
           (with-event (popup button-release-event (button x y))
             (if first-release
                 (setf first-release nil)
                 (progn
                   (format t "Popup: button release ~A at ~A,~A~%" button x y)
                   (close-window popup))))
           (with-event (popup close-event ())
             (format t "Popup window closed~%"))
           (show popup))))

    (with-objects
        (fc-dialog)
        ((win window :width 300 :height 350 :title "window | Barium test")
         (lxa label :parent win :x 20 :y 20 :text "x:" :padding 5)
         (cxa combobox :parent win :x 50 :y 23 :text "center" :editable nil
                       :items `(("nil" . nil) ("left" . :left)
                                ("center" . :center) ("right" . :right)
                                ("random" . :random)))
         (lya label :parent win :x 20 :y 60 :text "y:" :padding 5)
         (cya combobox :parent win :x 50 :y 63 :text "middle" :editable nil
                       :items `(("nil" . nil) ("top" . :top)
                                ("middle" . :middle) ("bottom" . :bottom)
                                ("random" . :random)))
         (chkbtn checkbutton :parent win :x 20 :y 103 :text "Transient")
         (btn button :parent win :x 20 :y 150 :text "Create window")
         (btn2 button :parent win :x 20 :y 200 :text "Open popup dialog")
         (btn3 button :parent win :x 20 :y 250 :text "Open file chooser dialog")
         (label label :parent win :x 20 :y 310 :font (make-font :slant :italic)
                      :text "Right-click for popup window "))

      (with-signal btn :clicked
        (with-objects ()
            ((w window :transient-for (when (get-checked chkbtn) win)
                       :exit-on-close-p nil
                       :x (cdr (get-selected-item cxa))
                       :y (cdr (get-selected-item cya))
                       :width 200 :height 160 :title "window | Barium test")
             (label label :parent w :x 25 :y 60
                          :text (if (get-checked chkbtn)
                                    "Transient window" "Normal window")))
          (with-event (w close-event ())
            (format t "Window closed~%"))
          (show w)))

      (with-signal btn2 :clicked
        (format t "User says: ")
        (popup-choice-dialog win #x0000aa #xfff0b0
                             "Have You Ever Been Experienced?"
                             "Yes" #'(lambda () (format t "Yes~%"))
                             "No" #'(lambda () (format t "No~%"))
                             "No idea" #'(lambda () (format t "No idea~%"))))

      (with-signal btn3 :clicked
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

      (with-event (win button-press-event (button x y))
        (cond ((= button 3)
               (make-popup win x y))))

      (show win))))

(define-barium-test test-multiple-windows ()
  (let (tws)
    (labels
        ((destroy-win (tw msg)
           (destroy-widget tw)
           (setf tws (delete tw tws))
           (if (> (length tws) 0)
               (format t "~A - ~A still open~%" msg (length tws))
               (progn
                 (format t "~A - all closed, exiting!~%" msg)
                 (exit-the-loop))))
         (make-win ()
           (with-objects ()
               ((tw window
                    :width 400 :height 240 :title "multiple-windows | Barium test"
                    :x :random :y :random :background :random
                    ;; Note: override window close policy for manual handling
                    :exit-on-close-p nil     ; N.B.: default is t
                    :destroy-on-close-p nil) ; N.B.: default is t
                (l1 label :parent tw :x 30 :y 50 :width 300 :padding 5
                          :background #xffff80 :text "I haven't made any, yet...")
                (b1 button :parent tw :x 30 :y 100 :text "Make one!")
                (b2 button :parent tw :x 180 :y 100 :width 200 :height 40
                           :x-align :left :y-align :top :background :inherit
                           :text "Window background!")
                (b3 button :parent tw :x 180 :y 140 :width 200 :height 40
                           :x-align :center :y-align :center
                           :text "Label background!")
                (b4 button :parent tw :x 180 :y 180 :width 200 :height 40
                           :x-align :right :y-align :bottom :text "Label color!")
                (cl button :parent tw :x 30 :y 150 :padding 10 :y-align :bottom
                           :font (make-font :family "times" :size 24 :weight :bold
                                            :slant :italic)
                           :text "Close me!"))
             (with-event (tw close-event ())
               (destroy-win tw "Window closed"))
             (with-event (tw button-release-event ())
               (destroy-win tw "Window clicked"))
             (with-signal b1 :clicked
               (set-text b1 "Make another!")
               (set-font l1 (make-font :family "liberation serif" :size 24
                                       :weight :bold :slant :italic))
               (set-text l1 (format nil "I made one at ~A!"
                                    (get-universal-time)))
               (make-win))
             (with-signal b2 :clicked
               (ba:set-background tw (random #x1000000)))
             (with-signal b3 :clicked
               (ba:set-background l1 (random #x1000000)))
             (with-signal b4 :clicked
               (ba:set-color l1 (random #x1000000)))
             (with-signal cl :clicked
               (destroy-win tw "Close button clicked"))

             (push tw tws)
             (format t "Open windows: ~A~%" (length tws))
             (show tw))))

      (make-win))))
