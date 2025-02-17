;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-top-window ()
  (let* ((top-win (make-instance 'top-window :width 615 :height 260
                                             :title "Barium test"))
         (label (make-instance 'label :parent top-win :x 30 :y 50
                                      :background #xffff80))
         (label2 (make-instance 'label :parent top-win :x 60 :y 100 :width 200
                                       :text "Are we there yet?"))
         (btn (make-instance 'button :parent top-win :x 30 :y 150
                                     :text "Click me!"))
         (img (make-instance 'image :source (test-image-path "white-queen")))
         (btn2 (make-instance 'button :parent top-win :x 280 :y 60
                                     :text "" :image img :image-scale 0.3))
         (chkbtn (make-instance 'checkbutton :parent top-win :x 390 :y 50
                                     :text "Batteries included"))
         (chkbtn2 (make-instance 'checkbutton :parent top-win :x 390 :y 85
                                              :text "Make it work"))
         (chkbtn3 (make-instance 'checkbutton :parent top-win :x 390 :y 120
                                              :text "All of the above!"
                                              :mark-color #x66cdaa))
         (entry (make-instance 'entry :parent top-win :x 30 :y 200)))
    (with-event (top-win configure-notify-event (width height))
      (trace-evt top-win configure-notify-event)
      (set-text label (format nil "~Ax~A" width height)))

    (bind top-win 'key-press-event #'trace-evt)
    (bind top-win 'key-release-event #'trace-evt)
    (bind top-win 'button-press-event #'trace-evt)
    (bind top-win 'button-release-event #'trace-evt)
    (bind top-win 'enter-notify-event #'trace-evt)
    (bind top-win 'leave-notify-event #'trace-evt)
    (bind top-win 'focus-in-event #'trace-evt)
    (bind top-win 'focus-out-event #'trace-evt)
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
             (close-window top-win))))
    (with-signal (chkbtn chkbtn2 chkbtn3) :toggled
      (format t "~S is now ~A~%" (get-text chkbtn) (get-checked chkbtn)))
    (with-signal (chkbtn3) :toggled
      (set-checked chkbtn (get-checked chkbtn3))
      (set-checked chkbtn2 (get-checked chkbtn3)))
    (with-signal btn2 :clicked
      (trace-evt btn2 :clicked))
    (bind btn 'button-release-event #'trace-evt)
    (format t "Created: ~A~%" top-win)
    (show top-win)))

(define-barium-test test-transient-and-popup-window ()
  (labels
      ((make-popup (pw x y)
         (let* ((first-release t)
                (bgcolor (random #x1000000))
                (popup (make-instance
                        'top-window :x x :y y :width 200 :height 200
                                    :title "Barium test" :background bgcolor
                                    :border-width 3 :border-color #xffff00
                                    :popup-for pw))
                (pbtn (make-instance 'button :parent popup :x 30 :y 30
                                             :text "Button in popup")))
           (make-instance 'label :parent popup :x 30 :y 120
                                 :background bgcolor
                                 :text "Right-click me...")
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

    (let* ((top-win (make-instance 'top-window :width 300 :height 300
                                               :title "Barium test"))
           (btn (make-instance 'button :parent top-win :x 30 :y 130
                                       :text "Create transient window"))
           (btn2 (make-instance 'button :parent top-win :x 30 :y 200
                                       :text "Open popup dialog")))

      (make-instance 'label :parent top-win :x 30 :y 50
                            :text "Right-click for popup window")

      (with-signal btn :clicked
        (let ((trwin (make-instance 'top-window :width 200 :height 160
                                                :title "Barium test"
                                                :transient-for top-win)))
          (make-instance 'label :parent trwin :x 25 :y 60
                                :text "Transient window")
          (with-event (trwin close-event ())
            (format t "Transient window closed~%"))
          (show trwin)))

      (with-signal btn2 :clicked
        (format t "User says: ")
        (popup-choice-dialog top-win #x0000aa #xfff0b0
                             "Have You Ever Been Experienced?"
                             "Yes" #'(lambda () (format t "Yes~%"))
                             "No" #'(lambda () (format t "No~%"))
                             "No idea" #'(lambda () (format t "No idea~%"))))

      (with-event (top-win button-press-event (button x y))
        (cond ((= button 3)
               (make-popup top-win x y))))

      (show top-win))))

(define-barium-test test-multiple-top-windows ()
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
           (let* ((tw (make-instance
                       'top-window
                       :width 400 :height 240 :title "Barium test"
                       :x :random :y :random :background :random
                       ;; Note: override window close policy for manual handling
                       :exit-on-close-p nil      ; N.B.: default is t
                       :destroy-on-close-p nil)) ; N.B.: default is t
                  (l1 (make-instance 'label :parent tw :x 30 :y 50 :width 300
                                            :text "I haven't made any, yet..."
                                            :padding 5 :background #xffff80))
                  (b1 (make-instance 'button :parent tw :x 30 :y 100
                                             :text "Make one!"))
                  (b2 (make-instance 'button :parent tw :x 180 :y 100
                                             :width 200 :height 40
                                             :x-align :left :y-align :top
                                             :text "Window background!"))
                  (b3 (make-instance 'button :parent tw :x 180 :y 140
                                             :width 200 :height 40
                                             :x-align :center :y-align :center
                                             :text "Label background!"))
                  (b4 (make-instance 'button :parent tw :x 180 :y 180
                                             :width 200 :height 40
                                             :x-align :right :y-align :bottom
                                             :text "Label color!"))
                  (cl (make-instance 'button :parent tw :x 30 :y 150
                                             :font (make-font :family "times"
                                                              :size 24
                                                              :weight :bold
                                                              :slant :italic)
                                             :padding 10 :y-align :bottom
                                             :text "Close me!")))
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

(define-barium-test test-grid ()
  (let* ((top-win (make-instance 'top-window :title "Barium test"))
         (label (make-instance 'label :parent top-win
                                      :text "Do you like ice-cream?"))
         (yes-but (make-instance 'button :parent top-win :text "Yes"))
         (no-but (make-instance 'button :parent top-win :text "No")))

    (grid-attach label 0 0 :colspan 2 :sticky "nsew")
    (grid-attach yes-but 1 0)
    (grid-attach no-but 1 1)

    (grid-col-configure top-win 0 :weight 0.5)
    (grid-col-configure top-win 1 :weight 1)
    (grid-row-configure top-win 0 :weight 1)

    (with-signal no-but :clicked
      (set-text label "Oh come on !!!"))
    (with-signal yes-but :clicked
      (close-window top-win))

    (show top-win)))

(define-barium-test test-grid-2 ()
  (let* ((top-win (make-instance 'top-window :title "Barium test"))
         (frame (make-instance 'label :parent top-win :text "Frame"))
         (name-label (make-instance 'label :parent top-win :text "Name"))
         (name (make-instance 'label :parent top-win :text "Text entry"))
         (cb-1 (make-instance 'button :parent top-win :text "Resize"
                                      :background #xffff44))
         (cb-2 (make-instance 'button :parent top-win :text "Move"
                                      :background #xff8844))
         (cb-3 (make-instance 'button :parent top-win :text "NOP"))
         (ok (make-instance 'button :parent top-win :text "OK"))
         (cancel (make-instance 'button :parent top-win :text "Cancel")))

    (grid-attach frame 0 0 :colspan 3 :rowspan 2 :sticky "nsew")
    (grid-attach name-label 0 3 :colspan 2 :sticky "nw" :pad-x 0)
    (grid-attach name 1 3 :colspan 2 :sticky "nsew" :pad-y 0 :pad-x 0)
    (grid-attach cb-1 2 0)
    (grid-attach cb-2 2 1)
    (grid-attach cb-3 2 2)
    (grid-attach ok 2 3)
    (grid-attach cancel 2 4)

    (grid-col-configure top-win 0 :weight 3)
    (grid-col-configure top-win 1 :weight 3)
    (grid-col-configure top-win 2 :weight 3)
    (grid-col-configure top-win 3 :weight 1)
    (grid-col-configure top-win 4 :weight 1)
    (grid-row-configure top-win 1 :weight 1)

    (bind top-win 'configure-notify-event #'trace-evt)
    (bind top-win 'map-notify-event #'trace-evt)
    (bind top-win 'unmap-notify-event #'trace-evt)
    (bind cancel 'configure-notify-event #'trace-evt)

    (with-signal cb-1 :clicked
      (resize top-win 300 150))
    (with-signal cb-2 :clicked
      (move top-win 200 100))
    (with-signal ok :clicked
      (close-window top-win))

    (show top-win)))

(define-barium-test test-grid-3 ()
  (let* ((top-win (make-instance 'top-window :title "Barium test"))
         (left (make-instance 'button :parent top-win :text "Left"
                                      :background #x88ff66))
         (right (make-instance 'button :parent top-win :text "Right"
                                       :background #x88ff66))
         (up (make-instance 'button :parent top-win :text "Up"
                                    :background #x88ff66))
         (down (make-instance 'button :parent top-win :text "Down"
                                      :background #x88ff66))
         (taller (make-instance 'button :parent top-win :text "Taller"
                                        :background #xffff66))
         (shorter (make-instance 'button :parent top-win :text "Shorter"
                                         :background #xffff66))
         (slimmer (make-instance 'button :parent top-win :text "Slimmer"
                                         :background #xffff66))
         (fatter (make-instance 'button :parent top-win :text "Fatter"
                                        :background #xffff66))
         (close (make-instance 'button :parent top-win :text "Close"
                                       :background #xffaa88)))

    (grid-attach up 1 2 :colspan 3)
    (grid-attach left 2 1 :rowspan 3)
    (grid-attach right 2 5 :rowspan 3)
    (grid-attach down 5 2 :colspan 3)
    (grid-attach taller 2 3)
    (grid-attach slimmer 3 2)
    (grid-attach close 3 3)
    (grid-attach fatter 3 4)
    (grid-attach shorter 4 3)

    (grid-col-configure top-win 3 :weight 1)
    (grid-row-configure top-win 3 :weight 1)

    (with-signal left :clicked
      (move top-win -10 0 :relative))
    (with-signal right :clicked
      (move top-win 10 0 :relative))
    (with-signal up :clicked
      (move top-win 0 -10 :relative))
    (with-signal down :clicked
      (move top-win 0 10 :relative))
    (with-signal taller :clicked
      (resize top-win 0 10 :relative))
    (with-signal fatter :clicked
      (resize top-win 10 0 :relative))
    (with-signal slimmer :clicked
      (resize top-win -10 0 :relative))
    (with-signal shorter :clicked
      (resize top-win 0 -10 :relative))
    (with-signal close :clicked
      (close-window top-win))

    (show top-win)))
