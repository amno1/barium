(in-package #:barium-test)

(define-barium-test test-top-window ()
  (let* ((top-win (make-instance 'top-window :width 300 :height 300
                                             :title "Barium test"))
         (label (make-instance 'label :parent top-win :x 30 :y 50
                                      :background #xffff80))
         (label2 (make-instance 'label :parent top-win :x 60 :y 100 :width 200
                                       :text "Are we there yet?"))
         (button (make-instance 'button :parent top-win :x 30 :y 150
                                        :text "Click me!"))
         (entry (make-instance 'entry :parent top-win :x 30 :y 200)))
    (bind top-win :configure-notify
          #'(lambda (win evt params cb-data)
              (trace-evt win evt params cb-data)
              (destructuring-bind (x y width height) params
                (declare (ignore x y))
                (set-text label (format nil "~Ax~A" width height)))))
    (bind top-win :key-press #'trace-evt)
    (bind top-win :key-release #'trace-evt)
    (bind top-win :button-press #'trace-evt)
    (bind top-win :button-release #'trace-evt)
    (bind top-win :enter-notify #'trace-evt)
    (bind top-win :leave-notify #'trace-evt)
    (bind top-win :focus-in #'trace-evt)
    (bind top-win :focus-out #'trace-evt)
    (bind button :enter-notify #'trace-evt)
    (bind button :leave-notify #'trace-evt)
    (bind button :focus-in #'trace-evt)
    (bind button :focus-out #'trace-evt)
    (bind button :key-press #'trace-evt)
    (bind button :key-release #'trace-evt)
    (bind button :clicked
          #'(lambda (win evt params cb-data)
              (trace-evt win evt params cb-data)
              (format t "Text entry contains ~A~%" (get-text entry))
              (set-text button "Clicked!")
              (set-text label2 "Getting there...")))
    (bind button :button-press
          #'(lambda (win evt params cb-data)
              (trace-evt win evt params cb-data)
              (cond ((= (second params) 2)
                     (set-x label 50)
                     (set-width label2 220))
                    ((= (second params) 3)
                     (on-close top-win)))))
    (bind button :button-release #'trace-evt)
    (format t "Created: ~A~%" top-win)
    (show top-win)))

(define-barium-test test-multiple-top-windows ()
  (let (tws)
    (labels
        ((destroy-win (tw msg)
           (destroy tw)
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
                                             :font "times-15:bold:italic"
                                             :padding 10 :text "Close me!")))
             (bnd tw :close
               (destroy-win tw "Window closed"))
             (bnd tw :button-release
               (destroy-win tw "Window clicked"))
             (bnd b1 :clicked
               (set-text b1 "Make another!")
               (set-font l1 "liberation serif-14:bold:italic")
               (set-text l1 (format nil "I made one at ~A!"
                                    (get-universal-time)))
               (make-win))
             (bnd b2 :clicked
               (ba:set-background tw (random #x1000000)))
             (bnd b3 :clicked
               (ba:set-background l1 (random #x1000000)))
             (bnd b4 :clicked
               (ba:set-color l1 (random #x1000000)))
             (bnd cl :clicked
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

    (bnd no-but :clicked
      (set-text label "Oh come on !!!"))
    (bnd yes-but :clicked
      (on-close top-win))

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

    (bind top-win :configure-notify #'trace-evt)
    (bind top-win :map-notify #'trace-evt)
    (bind top-win :unmap-notify #'trace-evt)
    (bind cancel :configure-notify #'trace-evt)

    (bnd cb-1 :clicked
      (resize top-win 300 150))
    (bnd cb-2 :clicked
      (move top-win 200 100))
    (bnd ok :clicked
      (on-close top-win))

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

    (bnd left :clicked
      (move top-win -10 0 :relative))
    (bnd right :clicked
      (move top-win 10 0 :relative))
    (bnd up :clicked
      (move top-win 0 -10 :relative))
    (bnd down :clicked
      (move top-win 0 10 :relative))
    (bnd taller :clicked
      (resize top-win 0 10 :relative))
    (bnd fatter :clicked
      (resize top-win 10 0 :relative))
    (bnd slimmer :clicked
      (resize top-win -10 0 :relative))
    (bnd shorter :clicked
      (resize top-win 0 -10 :relative))
    (bnd close :clicked
      (on-close top-win))

    (show top-win)))
