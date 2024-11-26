(in-package #:barium-test)

(define-barium-test test-xft ()
  (let* ((top-win (make-instance 'top-window :width 370 :height 230
                                             :title "Barium test"))
         (label (make-instance 'label :parent top-win :x 30 :y 50
                                      :text "Xft-drawn text and rect:"
                                      :padding 6 :background #xffff80))
         (button (make-instance 'button :parent top-win :x 30 :y 180
                                        :text "Draw!"))
         (close (make-instance 'button :parent top-win :x 280 :y 180
                                       :text "Close")))
    (declare (ignore label))
    (format t "Created: ~A~%" top-win)
    (let* ((dpy (ba::context-dpy ba::*context*))
           (smallfont (xft:font-open-name dpy
                                          (ba::context-screen ba::*context*)
                                          "dejavusansmono-12"))
           (bigfont (xft:font-open-name dpy
                                        (ba::context-screen ba::*context*)
                                        "times-24:italic"))
           (xftdraw (xft:draw-create dpy (widget-xwin top-win))))

      (show top-win)

      (with-signal button :clicked
        (ba:set-font button (make-font :family "liberation sans" :size 24
                                       :weight :bold))
        (xft:draw-rect xftdraw #xff6622 150 150 40 40)
        (xft:draw-string xftdraw bigfont #x6699cc 30 130
                         "Árvíztűrő tükörfúrógép")
        (format t "tex: ~A~%"
                (xft:text-extents dpy bigfont "Árvíztűrő tükörfúrógép")))

      (with-event (top-win button-press-event (x y))
        (let* ((txt (format nil "(~A,~A)" x y))
               (extents (xft:text-extents dpy smallfont txt)))
          (format t "txt: ~A~%exts: ~A~%" txt extents)
          (xft:draw-string xftdraw smallfont #x333333
                           (- x (getf extents :x-off))
                           (- y (getf extents :y-off))
                           txt)))
      (with-signal close :clicked
        (close-window top-win)))))

(define-barium-test test-fonts ()
  (let* ((dpy (ba::context-dpy ba::*context*))
         (screen (ba::context-screen ba::*context*))
         (fnames (xft:list-font-names dpy screen))
         (page-size 25)
         (page 0)
         nrs
         labels
         (top-win (make-instance 'top-window :title "Barium test"))
         (caption (make-instance 'label
                                 :parent top-win :padding 8
                                 :font (make-font :family "liberation mono")
                                 :x-align :center :color #x2020a0
                                 :background #xf0e0d0))
         (prev (make-instance 'button :parent top-win :text "Prev"))
         (next (make-instance 'button :parent top-win :text "Next"))
         (close (make-instance 'button :parent top-win :text "Close")))

    (flet
        ((update-page ()
           (loop for ix from 0 below page-size do
             (let* ((font-ix (+ (* page page-size) ix))
                    (font (nth font-ix fnames)))
               (set-text caption
                         (format nil "Fonts: Total ~A  Page ~A/~A"
                                 (length fnames)
                                 (1+ page)
                                 (ceiling (/ (length fnames) page-size))))
               (if font
                   (progn
                     (set-text (nth ix nrs) (format nil "~A" font-ix))
                     (set-font (nth ix labels) (make-font :family font))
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
        (let ((nr (make-instance 'label :parent top-win :text " " :padding 1
                                        :x-align :right :y-align :bottom))
              (label (make-instance 'label :parent top-win
                                           :background #xffffff :padding 1
                                           :y-align :bottom))
              (row (+ ix 2)))
          (setf nrs (append nrs (list nr)))
          (setf labels (append labels (list label)))
          (grid-attach nr row 0)
          (grid-attach label row 1 :colspan 3)
          (grid-row-configure top-win row :weight 1)))

      (update-page)

      (with-signal prev :clicked
        (when (> page 0)
          (decf page)
          (update-page)))

      (with-signal next :clicked
        (when (< page (1- (ceiling (/ (length fnames) page-size))))
          (incf page)
          (update-page)))

      (with-signal close :clicked
        (close-window top-win)))

    (show top-win)))
