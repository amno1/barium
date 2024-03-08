(defpackage :barium
  (:nicknames #:ba)
  (:use #:cl)
  (:export
   ;; Top-level symbols and library calls:
   #:*report-interval*
   #:*frames-per-second*
   #:with-barium
   #:bind #:unbind
   #:emit
   #:event-loop
   #:exit-loop
   #:make-gc

   ;; Generic actions on widgets:
   #:show #:hide
   #:destroy
   #:get-x #:get-y #:get-width #:get-height
   #:set-cursor
   #:get-background #:set-background
   #:set-color
   #:get-text #:set-text
   #:set-font

   ;; Fixed layout:
   #:resize #:move
   #:set-x #:set-y #:set-width #:set-height

   ;; Grid layout manager:
   #:grid-attach
   #:grid-detach
   #:grid-configure
   #:grid-col-configure
   #:grid-row-configure

   ;; Widget classes:
   #:widget
   #:kbd-arbiter #:kbd-receiver
   #:top-window
   #:label
   #:button
   #:entry
   #:gl-area

   ;; Special widget methods & vars
   ;; widget:
   #:widget-xwin
   ;; top-window:
   #:on-close
   #:*destroy-on-close-p* #:*exit-on-close-p*
   ;; gl-area:
   #:gl-make-current #:gl-swap-buffers

   ;; Xft
   #:xft-list-fonts
   #:xft-list-font-names
   #:xft-font-open-name
   #:xft-font-open-xfld
   #:xft-font-close
   #:xft-text-extents
   #:xft-draw-create
   #:xft-draw-destroy
   #:xft-draw-string
   #:xft-draw-rect

   ;; Callbacks (for specializing on derived classes)
   #:on-client-message #:on-destroy-notify
   #:on-configure-notify #:on-exposure
   #:on-map-notify #:on-unmap-notify
   #:on-enter-notify #:on-leave-notify
   #:on-focus-in #:on-focus-out
   #:on-button-press #:on-button-release
   #:on-key-press #:on-key-release
   #:on-relocate #:on-resize #:on-close
   #:draw
   #:%destroy

   ;; Utils
   #:get-xft-font
   #:text-x
   #:text-y
   ))
