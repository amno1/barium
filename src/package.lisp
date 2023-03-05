(defpackage :barium
  (:nicknames #:ba)
  (:use #:cl)
  (:export
   ;; Top-level symbols and library calls:
   #:*report-interval*
   #:*frames-per-second*
   #:with-barium
   #:bind
   #:unbind
   #:event-loop
   #:exit-loop

   ;; Generic actions on widgets:
   #:show #:hide
   #:destroy
   #:get-x #:get-y #:get-width #:get-height
   #:set-background
   #:set-color
   #:set-text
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
   #:top-window
   #:label
   #:button
   #:gl-area

   ;; Special widget methods & vars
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
   ))
