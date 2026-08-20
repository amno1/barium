;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(defun random-menu ()
  (loop for i from 0 below (+ 3 (random 10)) collect
        `(:text ,(random-word))))

(define-barium-test test-menubar-and-popup ()
  (with-objects
      (val1 val2 val3 zoom-val

       (img1 (make-instance 'image :source (test-image-path "xc20")))
       (img2 (make-instance 'image :source (test-image-path "xc52")))
       (img3 (make-instance 'image :source (test-image-path "xc62")))
       (img4 (make-instance 'image :source (test-image-path "xc150")))
       (img5 (make-instance 'image :source (test-image-path "white-queen")))
       (img6 (make-instance 'image :source (test-image-path "merida-kd")))

       (subm1 `((:text "&Zoom In"
                 :lambda ,(lambda () (format t "fn: Zoom In~%")))
                (:text "Zoom &Out")
                (:text "&Revert Zoom" :icon ,img5)
                :separator
                (:text "Zoom &25%" :signal :menu-zoom-25 :radio-value 25
                 :radio-fn ,(base:reader-fn zoom-val) :hotkey (:control :1))
                (:text "Zoom &50%" :signal :menu-zoom-50 :radio-value 50
                 :radio-fn ,(base:reader-fn zoom-val) :hotkey (:control :2))
                (:text "Zoom &1:1" :signal :menu-zoom-100 :radio-value 100
                 :radio-fn ,(base:reader-fn zoom-val) :hotkey (:control :3))))
       (menu1 `((:text "&New" :hotkey (:control :n))
                (:text "&Create" :hotkey (:m) :signal :menu-create)
                (:text "&Open" :hotkey (:control :o) :signal :menu-open
                 :lambda ,(lambda () (format t "fn: Open~%")))
                :separator
                (:text "&Zoom":menu ,subm1)
                :separator
                (:text "&Quit" :hotkey (:control :q)
                 :icon ,img6 :signal :menu-quit)))
       (menu2 `((:text "U&ndo" :hotkey (:backspace) :signal :menu-undo)
                (:text "&Redo")
                :separator
                (:text "C&ut" :hotkey (:delete) :signal :menu-cut)
                (:text "&Copy")
                (:text "&Paste" :hotkey (:insert) :signal :menu-insert)
                :separator
                (:text "&Move"
                 :menu ((:text "&Up" :hotkey (:shift :up) :signal :menu-up)
                        (:text "&Down" :hotkey (:shift :down) :signal :menu-down)
                        (:text "&Left" :hotkey (:shift :left) :signal :menu-left)
                        (:text "&Right" :hotkey (:shift :right) :signal :menu-right)
                        (:text "&Home" :hotkey (:0) :signal :menu-home)
                        (:text "&End" :hotkey (:control :end) :signal :menu-end)))))
       (menu3 `((:text "&All" :icon ,img5)
                (:text "N&one")
                (:text "I&nvert")
                :separator
                (:text "Random" :menu ,#'random-menu)))
       (main-menu
        `((:text "&File" :menu ,menu1 :icon ,img1)
          (:text "&Edit" :menu ,menu2 :icon ,img3)
          (:text "&Select" :menu ,menu3 :icon ,img2)
          (:text "&View" :menu ,menu1)
          (:text "&Tools" :icon ,img4
           :menu ((:text "Hamme&r & nails"
                   :signal :menu-hammer-nails
                   :tick-fn ,(base:reader-fn val1))
                  (:text "Sa&x"
                   :signal :menu-hammer-sax
                   :tick-fn ,(base:reader-fn val2))
                  (:text "&Glue" :hotkey (:control :g)
                   :signal :menu-hammer-glue
                   :tick-fn ,(base:reader-fn val3))
                  :separator
                  (:text "Hammer it up!" :active-fn ,(base:reader-fn val1))
                  (:text "Glue it up!" :active-fn ,(base:reader-fn val3))
                  :separator
                  (:text "Unavailable" :active nil)
                  (:text "Keyboard")
                  (:text "&R&D")))
          (:text "&Windows" :menu ,menu2)
          :separator
          (:text "Hel&p"
           :menu ((:text "User Guide" :icon ,img1
                   :hotkey (:f1) :signal :menu-help-guide)
                  (:text "Tip of the &day" :icon ,img2)
                  (:text "Sh&ortcuts" :icon ,img3
                   :hotkey (:alt :x) :signal :menu-help-shortcuts)
                  (:text "A&bout" :icon ,img4
                   :hotkey (:shift :control :capital-h)
                   :signal :menu-help-about))))))

      ((win window :width 500 :height 300 :title "menubar-and-popup | Barium test")

       (mb menubar :parent win :menu main-menu)

       (label label :parent win :x-align :center :y-align :middle
                    :text "Right-click (+ Shift, Control or Alt) for popups!"
                    :color #x303030)

       (close button :parent win :text "Close"))

    ;; Bind the hotkeys defined in the menu item slots to global hotkey
    ;; handlers emitting the corresponding menu item signals.
    ;; N.B.: This has to be called manually, because making it part of an
    ;; initialize-instance would cause multiple registrations in case of
    ;; shared menu structure, such as this example.
    ;; Also, this leaves you free to not use it and do everything by hand...
    (bind-hotkey-signals win main-menu)

    (bind-context-menu win main-menu)
    (bind-context-menu win menu1 '(:shift))
    (bind-context-menu win menu2 '(:control))
    (bind-context-menu win menu3 '(:alt))
    (bind-context-menu win subm1 '(:control :alt))

    (bind-context-menu close
                       `((:text "Easter egg" :icon ,img2)
                         (:text "Hidden treasure" :icon ,img3)))
    (bind-context-menu close
                       `((:text "Found what you were looking for?" :icon ,img1))
                       '(:shift))

    ;; N.B.: For simplicity, all menu signals are emitted on the toplevel window!
    (with-signal win :menu-hammer-nails (setf val1 (not val1)))
    (with-signal win :menu-hammer-sax (setf val2 (not val2)))
    (with-signal win :menu-hammer-glue (setf val3 (not val3)))
    (with-signal win :menu-quit (close-window win))

    (with-signal win :menu-zoom-25 (setf zoom-val 25))
    (with-signal win :menu-zoom-50 (setf zoom-val 50))
    (with-signal win :menu-zoom-100 (setf zoom-val 100))

    ;; Some more signal handlers to make signals visible:
    (macrolet
        ((ex-bind (&rest signals)
           `(progn
              ,@(loop for s in signals collect
                      `(with-signal win ,s
                         (format t "~&Activated: ~A~%" ,s))))))
      (ex-bind :menu-create :menu-open :menu-cut :menu-insert :menu-undo
               :menu-up :menu-down :menu-left :menu-right :menu-home :menu-end
               :menu-help-guide :menu-help-about :menu-help-shortcuts))

    (with-signal close :clicked
      (close-window win))

    (grid-pack win :columns 1 mb label close)
    (grid-col-configure-all win :weight 1)
    (grid-row-configure win 2 :weight 1)
    (show win)))
