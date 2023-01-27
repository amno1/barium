(defpackage :barium-test
  (:use #:cl #:xlib #:barium)
  (:nicknames #:ba-test)
  (:export
   #:test-menu
   #:test-top-window #:test-top-window-2
   #:test-grid #:test-grid-2 #:test-grid-3
   #:test-fonts))

(in-package #:barium-test)

(setf *print-circle* t)

(defun trace-evt (win evt params cb-data)
  (declare (ignore cb-data))
  (format t "~&evt on ~A:~%   ~A ~A~%" win evt params))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *menu*
    '(("Top-level window" . #'test-top-window)
      ("Multiple windows" . #'test-top-window-2)
      ("Grid 1" . #'test-grid)
      ("Grid 2" . #'test-grid-2)
      ("Grid 3" . #'test-grid-3)
      ("Fonts" . #'test-fonts))))

(defun test-menu ()
  (with-barium ()
    (let* ((top-win (make-instance 'top-window :title "Barium test"))
           (close (make-instance 'button :parent top-win :text "Close")))
      (macrolet
          ((gen-buttons ()
             `(progn
                ,@(loop
                    for (title . fun) in *menu*
                    for n = 0 then (1+ n) collect
                    `(let ((button (make-instance 'button :parent top-win
                                                          :text ,title)))
                       (grid-attach button ,n 0)
                       (grid-row-configure top-win ,n :weight 1)
                       (bind button :clicked
                             #'(lambda (win evt params cb-data)
                                 (declare (ignore win evt params cb-data))
                                 (bordeaux-threads:make-thread ,fun))))))))
        (gen-buttons))

      (grid-attach close (length *menu*) 0)
      (grid-row-configure top-win 1 :weight 1)
      (bind close :button-press
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (exit-loop)))

      (show top-win)
      (event-loop :timeout 0.05))))

(defun test-top-window ()
  (with-barium ()
    (let* ((top-win (make-instance 'top-window :width 300 :height 300
                                               :title "Barium test"))
           (label (make-instance 'label :parent top-win :x 30 :y 50
                                        :background #xffff80))
           (label2 (make-instance 'label :parent top-win :x 60 :y 100 :width 200
                                         :text "Are we there yet?"))
           (button (make-instance 'button :parent top-win :x 30 :y 150
                                          :text "Click me!")))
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
      (bind button :key-press #'trace-evt)
      (bind button :key-release #'trace-evt)
      (bind button :clicked
            #'(lambda (win evt params cb-data)
                (trace-evt win evt params cb-data)
                (set-text button "Clicked!")
                (set-text label2 "Getting there...")))
      (bind button :button-press
            #'(lambda (win evt params cb-data)
                (trace-evt win evt params cb-data)
                (cond ((= (second params) 2)
                       (set-x label 50)
                       (set-width label2 220))
                      ((= (second params) 3)
                       (exit-loop)))))
      (bind button :button-release #'trace-evt)
      (format t "Created: ~A~%" top-win)
      (show top-win)
      (event-loop :timeout 0.05))))

(defun test-top-window-2 ()
  (with-barium ()
    (let (tws)
      (labels
          ((destroy-win (tw msg)
             (destroy tw)
             (setf tws (delete tw tws))
             (if (> (length tws) 0)
                 (format t "~A - ~A still open~%" msg (length tws))
                 (progn
                   (format t "~A - all closed, exiting!~%" msg)
                   (exit-loop))))
           (make-win ()
             (let* ((tw (make-instance
                         'top-window
                         :width 360 :height 240 :title "Barium test"
                         :exit-on-close-p nil ; N.B.: default is t
                         :x :random :y :random :background :random))
                    (l1 (make-instance 'label :parent tw :x 30 :y 50 :width 300
                                              :text "I haven't made any, yet..."
                                              :background #xffff80))
                    (b1 (make-instance 'button :parent tw :x 30 :y 100
                                               :text "Make one!"))
                    (cl (make-instance 'button :parent tw :x 30 :y 150
                                               :text "Close me!")))
               (bind tw :close
                     #'(lambda (win evt params cb-data)
                         (declare (ignore win evt params cb-data))
                         (destroy-win tw "Window closed")))
               (bind tw :button-release
                     #'(lambda (win evt params cb-data)
                         (declare (ignore win evt params cb-data))
                         (destroy-win tw "Window clicked")))
               (bind b1 :clicked
                     #'(lambda (win evt params cb-data)
                         (declare (ignore win evt params cb-data))
                         (set-text b1 "Make another!")
                         (set-text l1 (format nil "I made one at ~A!"
                                              (get-universal-time)))
                         (make-win)))
               (bind cl :clicked
                     #'(lambda (win evt params cb-data)
                         (declare (ignore win evt params cb-data))
                         (destroy-win tw "Close button clicked")))

               (push tw tws)
               (format t "Open windows: ~A~%" (length tws))
               (show tw))))

        (make-win)
        (event-loop :timeout 0.05)
        (format t "Returned from event-loop~%")))))

(defun test-grid ()
  (with-barium ()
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

      (bind no-but :clicked
            #'(lambda (win evt params cb-data)
                (trace-evt win evt params cb-data)
                (set-text label "Oh come on !!!")))
      (bind yes-but :clicked
            #'(lambda (win evt params cb-data)
                (trace-evt win evt params cb-data)
                (exit-loop)))

      (show top-win)
      (event-loop :timeout 0.05))))

(defun test-grid-2 ()
  (with-barium ()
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

      (bind cb-1 :clicked
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (resize top-win 300 150)))

      (bind cb-2 :clicked
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (move top-win 200 100)))

      (bind ok :clicked
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (exit-loop)))

      (show top-win)
      (event-loop :timeout 0.05))))

(defun test-grid-3 ()
  (with-barium ()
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

      (macrolet
          ((bnd (wt evt &body body)
             `(bind ,wt ,evt
                    #'(lambda (win evt params cb-data)
                        (declare (ignorable win evt params cb-data))
                        ,@body))))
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
             (exit-loop)))

      (show top-win)
      (event-loop :timeout 0.05))))

(defun test-fonts (&optional (pattern "-misc-fixed-medium-*-iso10646-1"))
  (sb-profile:unprofile)
  (sb-profile:profile
   xlib:open-font xlib:create-gcontext xlib:draw-rectangle xlib:draw-lines
   xlib:draw-glyphs
   ba::process-events ba::bind ba::unbind ba::emit
   ba::layout ba::on-resize ba::draw ba::get-widget ba::set-geometry
   ba::on-configure-notify ba::on-map-notify ba::on-unmap-notify ba::on-exposure
   ba::on-enter-notify ba::on-leave-notify ba::on-focus-in ba::on-focus-out
   ba::on-button-press ba::on-button-release ba::on-key-press ba::on-key-release)

  (with-barium ()
    (let* ((fnames (xlib:list-font-names (ba::context-dpy ba::*context*) pattern))
           (page-size 25)
           (page 0)
           nrs
           labels
           (top-win (make-instance 'top-window :title "Barium test"))
           (caption (make-instance 'label :parent top-win))
           (prev (make-instance 'button :parent top-win :text "Prev"))
           (next (make-instance 'button :parent top-win :text "Next"))
           (close (make-instance 'button :parent top-win :text "Close")))

      (flet
          ((update-page ()
             (loop for ix from 0 below page-size do
               (let* ((font-ix (+ (* page page-size) ix))
                      (font (nth font-ix fnames)))
                 (set-text caption
                           (format nil "Fonts matching ~S: Total ~A  Page ~A/~A"
                                   pattern
                                   (length fnames)
                                   (1+ page)
                                   (ceiling (/ (length fnames) page-size))))
                 (if font
                     (progn
                       (set-text (nth ix nrs) (format nil "~A" font-ix))
                       (set-font (nth ix labels) font)
                       (set-text (nth ix labels) font))
                     (progn
                       (set-text (nth ix nrs) " ")
                       (set-text (nth ix labels) " ")))))))

        ;;(format t "~A~%" fnames)

        (grid-attach caption 0 0 :colspan 4)
        (grid-attach prev 1 0 :colspan 2)
        (grid-attach next 1 2)
        (grid-attach close 1 3)

        (grid-col-configure top-win 1 :weight 1)
        (grid-col-configure top-win 2 :weight 1)
        (grid-col-configure top-win 3 :weight 1)

        (loop for ix from 0 below page-size do
          (let ((nr (make-instance 'label :parent top-win :text " "))
                (label (make-instance 'label :parent top-win))
                (row (+ ix 2)))
            (setf nrs (append nrs (list nr)))
            (setf labels (append labels (list label)))
            (grid-attach nr row 0)
            (grid-attach label row 1 :colspan 3)
            (grid-row-configure top-win row :weight 1)))

        (update-page)

        (bind prev :clicked
              #'(lambda (win evt params cb-data)
                  (declare (ignore win evt params cb-data))
                  (when (> page 0)
                    (decf page)
                    (update-page))))

        (bind next :clicked
              #'(lambda (win evt params cb-data)
                  (declare (ignore win evt params cb-data))
                  (when (< page (1- (ceiling (/ (length fnames) page-size))))
                    (incf page)
                    (update-page))))

        (bind close :clicked
              #'(lambda (win evt params cb-data)
                  (declare (ignore win evt params cb-data))
                  (exit-loop))))

      (show top-win)
      (event-loop :timeout 0.05)))

  (sb-profile:report)
  (sb-profile:reset))
