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
      ("Two top windows" . #'test-top-window-2)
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
                       (bind button :button-press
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
      (event-loop :timeout 0.05)
      (hide top-win)
      (destroy top-win))))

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
      (bind top-win :exposure #'trace-evt)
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
      (bind button :button-press
            #'(lambda (win evt params cb-data)
                (trace-evt win evt params cb-data)
                (cond ((= (second params) 1)
                       (set-text button "Clicked!")
                       (set-text label2 "Getting there..."))
                      ((= (second params) 2)
                       (set-x label 50)
                       (set-width label2 220))
                      ((= (second params) 3)
                       (exit-loop)))))
      (bind button :button-release #'trace-evt)
      (format t "Created: ~A~%" top-win)
      (show top-win)
      (event-loop :timeout 0.05)
      (hide top-win)
      (destroy top-win))))

(defun test-top-window-2 ()
  (with-barium ()
    (let* ((tw1 (make-instance 'top-window :x 100 :y 100 :width 300 :height 300
                                           :title "Barium test"))
           (l1 (make-instance 'label :parent tw1 :x 30 :y 50 :width 200
                                     :background #xffff80))
           (b1 (make-instance 'button :parent tw1 :x 30 :y 150
                                      :text "No.1"))
           (tw2 (make-instance 'top-window :x 500 :y 100 :width 300 :height 300
                                           :title "Barium test"))
           (l2 (make-instance 'label :parent tw2 :x 30 :y 50 :width 200
                                     :background #xffff80))
           (b2 (make-instance 'button :parent tw2 :x 30 :y 150
                                      :text "No.2")))

      (bind b1 :button-press
            #'(lambda (win evt params cb-data)
                (trace-evt win evt params cb-data)
                (cond ((= (second params) 1)
                       (set-text b1 "Clicked!")
                       (set-text l1 "Getting there..."))
                      ((= (second params) 2)
                       (set-x l1 50)
                       (set-width l1 220))
                      ((= (second params) 3)
                       (exit-loop)))))

      (bind b2 :button-press
            #'(lambda (win evt params cb-data)
                (trace-evt win evt params cb-data)
                (cond ((= (second params) 1)
                       (set-text b2 "Clicked!")
                       (set-text l2 "Getting there..."))
                      ((= (second params) 2)
                       (set-x l2 50)
                       (set-width l2 220))
                      ((= (second params) 3)
                       (exit-loop)))))

      (show tw1)
      (show tw2)
      (event-loop :timeout 0.05)
      (hide tw1)
      (hide tw2)
      (destroy tw1)
      (destroy tw2))))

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

      (bind no-but :button-press
            #'(lambda (win evt params cb-data)
                (trace-evt win evt params cb-data)
                (set-text label "Oh come on !!!")))
      (bind yes-but :button-press
            #'(lambda (win evt params cb-data)
                (trace-evt win evt params cb-data)
                (exit-loop)))

      (show top-win)
      (event-loop :timeout 0.05)
      (hide top-win)
      (destroy top-win))))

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

      (bind cb-1 :button-press
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (resize top-win 300 150)))

      (bind cb-2 :button-press
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (move top-win 200 100)))

      (bind ok :button-press
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (exit-loop)))

      (show top-win)
      (event-loop :timeout 0.05)
      (hide top-win)
      (destroy top-win))))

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

      (bind left :button-press
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (let ((x (slot-value top-win 'ba::x)) ;; FIXME getters for x y width height
                      (y (slot-value top-win 'ba::y)))
                  (move top-win (- x 10) y))))

      (bind right :button-press
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (let ((x (slot-value top-win 'ba::x))
                      (y (slot-value top-win 'ba::y)))
                  (move top-win (+ x 10) y))))

      (bind up :button-press
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (let ((x (slot-value top-win 'ba::x))
                      (y (slot-value top-win 'ba::y)))
                  (move top-win x (- y 10)))))

      (bind down :button-press
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (let ((x (slot-value top-win 'ba::x))
                      (y (slot-value top-win 'ba::y)))
                  (move top-win x (+ y 10)))))

      (bind taller :button-press
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (let ((width (slot-value top-win 'ba::width))
                      (height (slot-value top-win 'ba::height)))
                  (resize top-win width (+ height 10)))))

      (bind fatter :button-press
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (let ((width (slot-value top-win 'ba::width))
                      (height (slot-value top-win 'ba::height)))
                  (resize top-win (+ width 10) height))))

      (bind slimmer :button-press
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (let ((width (slot-value top-win 'ba::width))
                      (height (slot-value top-win 'ba::height)))
                  (resize top-win (- width 10) height))))

      (bind shorter :button-press
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (let ((width (slot-value top-win 'ba::width))
                      (height (slot-value top-win 'ba::height)))
                  (resize top-win width (- height 10)))))

      (bind close :button-press
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (exit-loop)))

      (show top-win)
      (event-loop :timeout 0.05)
      (hide top-win)
      (destroy top-win))))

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

        (bind prev :button-press
              #'(lambda (win evt params cb-data)
                  (declare (ignore win evt params cb-data))
                  (when (> page 0)
                    (decf page)
                    (update-page))))

        (bind next :button-press
              #'(lambda (win evt params cb-data)
                  (declare (ignore win evt params cb-data))
                  (when (< page (1- (ceiling (/ (length fnames) page-size))))
                    (incf page)
                    (update-page))))

        (bind close :button-press
              #'(lambda (win evt params cb-data)
                  (declare (ignore win evt params cb-data))
                  (exit-loop))))

      (show top-win)
      (event-loop :timeout 0.05)
      (hide top-win)
      (destroy top-win)))

  (sb-profile:report)
  (sb-profile:reset))
