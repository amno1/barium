;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-menubar-and-popup ()
  (with-objects
      ((subm1 `((:text "&Zoom In")
                (:text "Zoom &Out")
                (:text "Zoom &1:1")
                (:text "&Revert Zoom")))
       (menu1 `((:text "&New")
                (:text "&Create")
                (:text "&Open" :signal :menu-open)
                (:text "&Zoom  >" :menu ,subm1)
                (:text "&Quit" :signal :menu-quit)))
       (menu2 `((:text "U&ndo")
                (:text "&Redo")
                (:text "C&ut")
                (:text "&Copy")
                (:text "&Paste")))
       (menu3 `((:text "&All")
                (:text "N&one")
                (:text "I&nvert")))
       (main-menu
        `((:text "&File" :menu ,menu1)
          (:text "&Edit" :menu ,menu2)
          (:text "&Select" :menu ,menu3)
          (:text "&View" :menu ,menu1)
          (:text "&Tools"
           :menu ((:text "Hamme&r & nails")
                  (:text "Sa&x")
                  (:text "&Glue")
                  (:text "Keyboard")
                  (:text "&R&D")))
          (:text "&Windows" :menu ,menu2)
          (:text "Hel&p"
           :menu ((:text "User Guide")
                  (:text "Tip of the &day")
                  (:text "Sh&ortcuts")
                  (:text "A&bout"))))))

      ((win window :width 500 :height 300 :title "menubar-and-popup | Barium test")

       (mb menubar :parent win :menu main-menu)

       (label label :parent win :x-align :center :y-align :middle
                    :text "Right-click (+ Shift, Control or Alt) for popups!"
                    :color #x303030)

       (close button :parent win :text "Close"))

    ;; N.B.: For simplicity, signals are emitted on the toplevel window!
    (with-signal win :menu-open (format t "~&Activated: menu-open~%"))
    (with-signal win :menu-help (format t "~&Activated: menu-help~%"))
    (with-signal win :menu-quit (close-window win))

    (with-event (win button-press-event (button state x y))
      (when (= 3 button)
        (cond ((null state)
               (popup-menu win x y main-menu))
              ((equal state '(:shift))
               (popup-menu win x y menu1))
              ((equal state '(:control))
               (popup-menu win x y menu2))
              ((equal state '(:alt))
               (popup-menu win x y menu3)))))

    (with-signal close :clicked
      (close-window win))

    (grid-pack win :columns 1 mb label close)
    (grid-col-configure-all win :weight 1)
    (grid-row-configure win 2 :weight 1)
    (show win)))
