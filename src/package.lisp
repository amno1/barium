(defpackage :barium
  (:nicknames #:ba)
  (:use #:cl)
  (:export
   ;; Top-level symbols and library calls:
   #:*report-interval*
   #:*frames-per-second*
   #:with-barium
   #:bind #:unbind #:with-event #:with-signal
   #:emit
   #:event-loop
   #:exit-loop
   #:make-gc

   ;; Events
   #:client-message-event
   #:configure-notify-event
   #:destroy-notify-event
   #:map-notify-event
   #:unmap-notify-event
   #:exposure-event
   #:enter-notify-event
   #:leave-notify-event
   #:focus-in-event
   #:focus-out-event
   #:button-press-event
   #:button-release-event
   #:key-press-event
   #:key-release-event

   #:relocate-event
   #:resize-event
   #:close-event

   ;; Generic actions on widgets:
   #:redraw
   #:show #:hide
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
   #:canvas
   #:top-window
   #:xft-drawable
   #:label
   #:button
   #:entry
   #:gl-area

   ;; Special widget methods & vars
   ;; widget:
   #:widget-xwin
   #:destroy-widget
   ;; top-window:
   #:close-window
   #:*destroy-on-close-p* #:*exit-on-close-p*
   ;; gl-area:
   #:gl-make-current #:gl-swap-buffers
   ;; canvas:
   #:with-cairo
   ;; refresher:
   #:refresh-enable #:refresh-disable #:with-refresh

   ;; Callbacks (for specializing on derived classes)
   #:on-event
   #:draw
   #:refresh
   #:destroy

   ;; Utils
   #:get-xft-font
   #:make-font
   #:select-font
   #:set-source-rgb
   #:text-x
   #:text-y
   ))
