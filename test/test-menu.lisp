(in-package #:barium-test)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *menu*
    '(("Top-level window" . #'test-top-window-body)
      ("Multiple windows" . #'test-top-window-2-body)
      ("Grid 1" . #'test-grid-body)
      ("Grid 2" . #'test-grid-2-body)
      ("Grid 3" . #'test-grid-3-body)
      ("Xft" . #'test-xft-body)
      ("Fonts" . #'test-fonts-body)
      ("Chessboard" . #'test-chessboard-body)
      ("GL area" . #'test-gl-body)
      ("GL two areas" . #'test-gl-2-body)
      ("GL array" . #'test-gl-array-body)
      ("GL gears" . #'test-gl-gears-body)
      ("GL shader-vao" . #'test-gl-shader-vao-body))))

(defun test-menu ()
  (sb-profile:unprofile)
  (sb-profile:profile
   xlib:create-gcontext xlib:draw-lines
   ba::process-events ba::bind ba::unbind ba::emit
   ba::layout ba::on-resize ba::draw ba::get-widget ba::set-geometry
   ba::gl-make-current ba::gl-swap-buffers
   ba::xft-font-open-name ba::xft-draw-string ba::xft-draw-rect
   ba::on-configure-notify ba::on-map-notify ba::on-unmap-notify ba::on-exposure
   ba::on-enter-notify ba::on-leave-notify ba::on-focus-in ba::on-focus-out
   ba::on-button-press ba::on-button-release ba::on-key-press ba::on-key-release)

  (with-barium ()
    (let* ((top-win (make-instance 'top-window :title "Barium test"))
           (close (make-instance 'button :parent top-win :text "Close"
                                         :focus-id (1+ (length *menu*)))))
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
                                 (funcall ,fun))))))))
        (gen-buttons))

      (grid-attach close (length *menu*) 0)
      (grid-row-configure top-win (length *menu*) :weight 1)
      (bind close :clicked
            #'(lambda (win evt params cb-data)
                (declare (ignore win evt params cb-data))
                (on-close top-win)))

      (show top-win)
      (event-loop)))

  (sb-profile:report)
  (sb-profile:reset))
