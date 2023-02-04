(in-package #:barium-test)

(define-barium-test test-fonts
  (let* ((pattern "-misc-fixed-medium-*-iso10646-1")
         (fnames (xlib:list-font-names (ba::context-dpy ba::*context*) pattern))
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
