(in-package #:barium-test)

(defun popup-menu (display screen root-window top-window black white x y)
  (declare (ignore screen black))
  (multiple-value-bind (xr yr nn)
      (xlib:translate-coordinates top-window x y root-window)
    (format t "coords: ~Ax~A~%" xr yr)
    (let ((menu-window (xlib:create-window
                        :parent root-window
                        :override-redirect 1
                        :x xr :y yr
                        :width 100 :height 400
                        :background #xffffff;white
                        :event-mask (xlib:make-event-mask :exposure
                                                          :key-press
                                                          :button-press
                                                          :structure-notify))))
      (xlib:map-window menu-window)
      (xlib:event-case (display :force-output-p t :discard-p t)
        (:key-press (event-window state code x y)
                  (format t "popup key-press on ~A state=~A code=~A x=~A y=~A~%"
                          event-window state code x y)
                  ;(xlib:destroy-window menu-window)
                  nil)
        (:button-press ()
                       (format t "button-in-popup~%")
                       (xlib:destroy-window menu-window)
                       t)))))

(defun example (width height &optional (host ""))
  (let* ((display (xlib:open-display host))
         (screen (first (xlib:display-roots display)))
         (black (xlib:screen-black-pixel screen))
         (white (xlib:screen-white-pixel screen))
         (root-window (xlib:screen-root screen))
         (font (xlib:open-font display "-misc-fixed-medium-r-normal--*-*-*-*-*-90-*-*"))
         (gc (xlib:create-gcontext
              :drawable root-window
              :font (xlib:font-id font)
              :foreground white
              :background black))
         ;(red (xlib:lookup-color (xlib:window-colormap root-window) "red"))
         ;(green (xlib:lookup-color (xlib:window-colormap root-window) "green"))
         (top-window (xlib:create-window
                      :parent root-window
                      :x 0 :y 0
                      :width width :height height
                      :background black
                      :event-mask (xlib:make-event-mask :exposure
                                                        :key-press
                                                        :button-press
                                                        :button-release
                                                        :button-1-motion
                                                        :structure-notify)))
         (sub-window (xlib:create-window
                      :parent top-window
                      :x (truncate width 4) :y (truncate width 4)
                      :width (truncate width 4) :height (truncate height 4)
                      :background #xff0000 ;red
                      :border-width 1 :border white
                      :event-mask (xlib:make-event-mask :key-press
                                                        :button-press)))
         (rep-window (xlib:create-window
                      :parent root-window
                      :override-redirect 1
                      :x 200 :y 200
                      :width 30 :height 30
                      :background #x00ff00))) ; green
    (format t "screen WxH = ~Ax~A~%"
            (xlib:screen-width screen) (xlib:screen-height screen))
    (format t "top: ~A wid=~A  sub: ~A wid=~A~%"
            top-window (xlib:window-id top-window)
            sub-window (xlib:window-id sub-window))
    (format t "roots = ~A~%" (display-roots display))
    (xlib:change-property top-window :wm_name "CLX example" :string 8
                          :transform #'char-code)
    (xlib:map-window top-window)
    (xlib:map-window sub-window)
    (xlib:map-window rep-window)

    (xlib:event-case (display :force-output-p t :discard-p t)
      (:configure-notify (width height)
                         (format t "width=~A height=~A~%" width height)
                         nil)
      (:exposure (count)
                 (format t "Exposed, count=~A~%" count)
                 (when (eql count 0)
                   (xlib:draw-line top-window gc 0 height width 0)
                   (xlib:draw-line top-window gc 0 0 width height)
                   (xlib:draw-glyphs top-window gc 20 50 "Hello World!")
                   (xlib:draw-glyphs sub-window gc 10 10 "Inside?")
                   (xlib:draw-glyphs rep-window gc 3 10 "REP"))
                 nil)
      (:button-press (event-window state code x y)
                     (format t "button-press on ~A state=~A code=~A x=~A y=~A~%"
                             event-window state code x y)
                     nil)
      (:button-release (event-window state code x y)
                     (format t "button-release on ~A state=~A code=~A x=~A y=~A~%"
                             event-window state code x y)
                     (cond ((and (eql event-window sub-window)
                                 (= code 1))
                            (format t "clicked on sub-window~%")
                            (setf (xlib:drawable-x sub-window) 10
                                  (xlib:drawable-y sub-window) 90)
                            ;;(xlib:unmap-window sub-window)
                            ;;(xlib:destroy-window sub-window)
                            nil)
                           ((= code 3)
                            (popup-menu display screen root-window top-window black white x y)
                            t)
                           (t
                            ;;(xlib:map-window sub-window)
                            (popup-menu display screen root-window top-window black white x y)
                            nil)))
      (:key-press (event-window state code x y)
                  (format t "key-press on ~A state=~A code=~A x=~A y=~A~%"
                          event-window state code x y)
                  (when (and (xlib:window-equal event-window top-window)
                             (= code 65))
                    (format t "reparent!~%")
                    (reparent-window rep-window top-window 200 200))

                  ;;(xlib:circulate-window-down top-window)
                  nil)
      (:motion-notify (state code x y)
                  (format t "motion-notify state=~A code=~A x=~A y=~A~%"
                          state code x y)
                  (xlib:circulate-window-down top-window)
                  nil))
    (xlib:destroy-window top-window)
    (xlib:close-display display)))
