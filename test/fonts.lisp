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
    (let ((smallfont (ba:xft-font-open-name
                      (ba::context-dpy ba::*context*)
                      (ba::context-screen ba::*context*)
                      "dejavusansmono-12"))
          (bigfont (ba:xft-font-open-name
                    (ba::context-dpy ba::*context*)
                    (ba::context-screen ba::*context*)
                    "times-24:italic"))
          (xftdraw (ba:xft-draw-create (widget-xwin top-win))))

      (show top-win)

      (bnd button :clicked
        (ba:set-font button "liberation sans-14:bold")
        (ba:xft-draw-rect xftdraw #xff6622 150 150 40 40)
        (ba:xft-draw-string xftdraw bigfont #x6699cc 30 130
                             "Árvíztűrő tükörfúrógép")
        (format t "tex: ~A~%"
                (ba:xft-text-extents bigfont "Árvíztűrő tükörfúrógép"))


        ;; TODO make a completely different example out of this!
        (let* (;; GETTING IMAGE DATA WORKS:
               (img (xlib:get-image (widget-xwin top-win)
                                    :x 30 :y 170 :width 25 :height 25
                                    :result-type 'xlib::image-z))
               ;; CREATING A PIXMAP WORKS:
               (px (xlib:create-pixmap :width 150 :height 150 :depth 24
                                       :drawable (widget-xwin top-win)))
               ;(copy-img (xlib:copy-image img))
               (gc (ba:make-gc)))
          (format t "image: ~A~%" img)
          ;(format t "pixarray of image: ~A~%" (xlib:image-z-pixarray img))
          (format t "pixmap: ~A~%" px)
          ;(format t "copy: ~A~%" copy-img)
          ;(format t "format: ~A~%" (xlib::image-format img))
          ;(format t "depth: ~A~%" (xlib::image-depth img))

          ;; PUTTING AN IMAGE BACK ON DRAWABLE WORKS:
          (xlib:put-image (widget-xwin top-win) gc img
                          :x 0 :y 0 :width 25 :height 25)
          ;; WE CAN EVEN RENDER THE IMAGE TO A PIXMAP:
          (xlib:put-image px gc img
                          :x 0 :y 0 :width 25 :height 25)

          ;; COPYING FROM DRAWABLE TO DRAWABLE (WINDOW / PIXMAP) WORKS:
          ;(xlib:copy-area (widget-xwin top-win) gc 30 100 100 100
          ;                (widget-xwin top-win) 0 0)
          ;(xlib:copy-area (widget-xwin top-win) gc 30 100 100 100
          ;                px 0 0)
          (xlib:copy-area px gc 0 0 150 150
                          (widget-xwin top-win) 200 0)

          ;; FIXME: should support getting image data from PIXMAPS
          ;; Error: NIL instead of VISUAL-INFO
          ;(let ((img-from-px (xlib:get-image px
          ;                                   :x 0 :y 0 :width 25 :height 25
          ;                                   :result-type 'xlib::image-z)))
          ;  (format t "image from pixmap: ~A~%" img-from-px))
          )
        )

      (bind top-win :button-press
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt cb-data))
                (destructuring-bind (code btn x y) params
                  (declare (ignore code btn))
                  (let* ((txt (format nil "(~A,~A)" x y))
                         (extents (ba::xft-text-extents smallfont txt)))
                    (format t "txt: ~A~%exts: ~A~%" txt extents)
                    (ba:xft-draw-string xftdraw smallfont #x333333
                                        (- x (getf extents :x-off))
                                        (- y (getf extents :y-off))
                                        txt)))))
      (bnd close :clicked
        (on-close top-win)))))

(define-barium-test test-fonts ()
  (let* ((fnames (ba:xft-list-font-names))
         (page-size 25)
         (page 0)
         nrs
         labels
         (top-win (make-instance 'top-window :title "Barium test"))
         (caption (make-instance 'label :parent top-win :padding 8
                                        :font "liberation mono-14"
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

      (bnd prev :clicked
        (when (> page 0)
          (decf page)
          (update-page)))

      (bnd next :clicked
        (when (< page (1- (ceiling (/ (length fnames) page-size))))
          (incf page)
          (update-page)))

      (bnd close :clicked
        (on-close top-win)))

    (show top-win)))
