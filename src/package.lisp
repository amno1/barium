;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(defpackage :barium
  (:use #:cl)
  (:local-nicknames (:base :barium-base)
                    (:posix :barium-base.posix)
                    (:cairo :barium.cairo)
                    (:glx :barium.glx)
                    (:xft :barium.xft)
                    (:xlib :barium.xlib)
                    (:cg.pathnames :com.gigamonkeys.pathnames))
  (:import-from :barium-base
   #:with-objects)
  (:import-from :barium.xlib
   #:x-error)
  (:export
   ;; Re-exported imported symbols:
   #:with-objects
   #:x-error

   ;; Top-level symbols and library calls & macros:
   #:*report-interval*
   #:*frames-per-second*
   #:with-barium
   #:*x-synchronous* #:with-x-errors-ignored

   ;; Config store:
   #:config-store
   #:load-props #:save-props
   #:merge-props
   #:get-props
   #:config-merged-event

   ;; Event source object, event handling:
   #:event-source
   #:emit #:bind #:unbind
   #:with-event #:with-signal
   #:with-signal-on-value-change

   ;; Event loop:
   #:add-event-source #:remove-event-source #:clear-event-sources
   #:event-loop #:exit-loop

   ;; Events
   #:client-message-event
   #:property-notify-event
   #:selection-clear-event
   #:selection-notify-event
   #:selection-request-event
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
   #:motion-notify-event

   #:relocate-event
   #:resize-event
   #:close-event

   ;; Generic actions on widgets:
   #:redraw
   #:show #:hide
   #:focus
   #:set-active #:get-active
   #:set-focus-enabled
   #:get-x #:get-y #:get-width #:get-height
   #:set-cursor #:unset-cursor
   #:get-background #:set-background
   #:set-color
   #:get-text #:set-text
   #:get-font #:set-font
   #:get-padding #:set-padding
   #:get-x-align #:set-x-align
   #:get-y-align #:set-y-align
   #:add-event-flags #:remove-event-flags
   #:select-input-on-foreign

   ;; Keyboard shortcuts:
   #:register-key
   #:with-registered-key

   ;; Fixed layout:
   #:resize #:move
   #:set-x #:set-y #:set-width #:set-height

   ;; Grid layout manager:
   #:base-height #:base-width #:set-base-size
   #:grid-attach
   #:grid-detach
   #:grid-configure
   #:grid-col-configure #:grid-col-configure-all
   #:grid-row-configure #:grid-row-configure-all
   #:grid-pack

   ;; Widget classes:
   #:widget
   #:container
   #:active-settable
   #:kbd-arbiter #:kbd-receiver
   #:canvas
   #:window
   #:label
   #:textview #:textedit
   #:button
   #:checkbutton
   #:entry
   #:range
   #:hscrollable #:hscrollbar
   #:vscrollable #:vscrollbar
   #:scrollbox
   #:hslider #:vslider
   #:listbox
   #:combobox
   #:hpane #:vpane
   #:gl-area
   #:image
   #:notebook
   #:menu #:menu-item
   #:menubar #:menubar-item

   ;; Special widget methods & vars
   ;; widget:
   #:widget-parent
   #:widget-xwin
   #:destroy-widget
   #:grab-input #:ungrab-input
   ;; window:
   #:set-title
   #:raise
   #:close-window
   #:*destroy-on-close-p* #:*exit-on-close-p*
   ;; menu:
   #:make-menu-item
   #:popup-menu
   #:bind-context-menu
   #:bind-hotkey-signals
   ;; entry:
   #:get-value
   #:entry-convert-integer
   #:entry-convert-number
   ;; checkbutton:
   #:checkbutton-checked #:get-checked #:set-checked
   ;; gl-area:
   #:gl-make-current #:gl-swap-buffers
   ;; canvas:
   #:with-cairo
   ;; textview:
   #:set-wrap
   ;; range:
   #:range-min #:range-max #:range-page #:range-step #:range-current
   #:set-range-min #:set-range-max #:set-range-page #:set-range-step
   #:set-range-current
   ;; scrollbar:
   #:get-range
   #:hscrollbar-bind #:vscrollbar-bind
   #:x-scroll #:set-x-scroll
   #:y-scroll #:set-y-scroll
   ;; scrollbox:
   #:get-hscrollbar #:get-vscrollbar #:get-client
   ;; slider:
   #:get-range #:get-reversed #:get-taper
   ;; listbox:
   #:get-items #:set-items
   #:get-select-mode #:set-select-mode
   #:get-selected #:set-selected
   ;; combobox:
   #:combobox-entry #:combobox-button
   #:get-editable #:set-editable
   #:get-selected-item
   ;; notebook:
   #:append-page #:insert-page #:delete-page
   #:get-page-count
   #:selected-page #:set-selected-page
   #:make-notebook-tab-with-image

   ;; Callbacks (for specializing on derived classes)
   #:on-event
   #:draw
   #:destroy

   ;; Image
   #:get-source #:set-source
   #:get-width #:get-height
   #:get-surface

   ;; Dialogs
   #:popup-choice-dialog
   #:message-dialog
   #:file-chooser-dialog #:file-chooser-closed-event
   #:singleton-window

   ;; Utils
   #:filter-kbd-state #:simple-kbd-state #:simple-pointer-state
   #:get-prop-value
   #:intern-atom #:decode-atom
   #:cached-text-extents #:clear-text-extents-cache #:gc-text-extents-cache
   #:make-font
   #:select-font
   #:set-source-rgb #:set-source-rgba
   #:rgb-red #:rgb-green #:rgb-blue
   #:rgba-red #:rgba-green #:rgba-blue #:rgba-alpha
   #:rgb-adjust-lumi
   #:text-x
   #:text-y
   #:layout-text
   #:draw-border
   #:draw-focus-indicator
   #:draw-figure
   ))
