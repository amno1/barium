(defpackage :barium
  (:nicknames #:ba)
  (:use #:cl)
  (:export
   ;; Top-level library calls:
   #:with-barium
   #:bind
   #:unbind
   #:event-loop
   #:exit-loop
   ;; Generic actions on widgets:
   #:show #:hide
   #:destroy
   #:get-x #:get-y #:get-width #:get-height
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
   #:top-window
   #:label
   #:button))
