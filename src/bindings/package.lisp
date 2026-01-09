;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(defpackage :posix
  (:use #:cl #:cffi)
  (:export
   #:+errno+ #:strerror
   #:poll
   #:setlocale #:LC_ALL
   #:getenv
   #:waitpid #:WNOHANG
   #:kill #:SIGKILL #:SIGTERM))

(defpackage :barium-ext
  (:nicknames #:ba-ext)
  (:use #:cl #:cffi)
  (:export
   #:procinfo
   #:procinfo-pid #:procinfo-exit-code
   #:procinfo-fd-in #:procinfo-fd-out #:procinfo-fd-err
   #:wait-process #:process-alive-p
   #:terminate-process
   #:shell
   #:make-fd-stream))

(defpackage :xlib
  (:use #:cl #:cffi)
  (:export
   ;; types
   #:drawable #:visual-info
   ;; functions
   #:charcode-keysym
   #:visual-info-decompose
   #:open-display #:close-display #:with-current-display
   #:max-request-size #:extended-max-request-size
   #:connection-number
   #:default-screen #:default-root-window #:default-depth
   #:default-visual #:default-colormap
   #:display-width #:display-height
   #:free
   #:create-window #:destroy-window
   #:map-window #:map-subwindows
   #:unmap-window #:unmap-subwindows
   #:get-geometry #:set-geometry
   #:move-window #:resize-window #:move-resize-window
   #:raise-window
   #:query-tree #:translate-coordinates #:query-pointer
   #:get-window-property #:list-properties #:delete-property
   #:change-property
   #:set-selection-owner #:get-selection-owner #:convert-selection
   #:set-window-background
   #:define-cursor #:undefine-cursor
   #:intern-atom #:get-atom-name
   #:create-font-cursor #:free-cursor
   #:create-colormap
   #:select-input
   #:flush #:sync #:pending
   #:event-case
   #:send-event #:send-selection-notify
   #:grab-pointer #:ungrab-pointer
   #:grab-keyboard #:ungrab-keyboard
   #:set-input-focus
   #:open-im #:get-im-values
   #:xim-query-input-style #:xim-has-input-style
   #:create-ic #:destroy-ic
   #:filter-event #:xmb-lookup-string
   #:store-name
   #:size-hints #:make-size-hints #:merge-size-hints
   #:get-wm-normal-hints #:set-wm-normal-hints
   #:set-wm-protocols #:set-wm-hints
   #:client-message-get-protocol-event #:client-message-get-timestamp
   #:set-transient-for-hint
   #:lookup-string))

(defpackage :xft
  (:use #:cl #:cffi)
  (:export
   #:list-fonts
   #:list-font-names))

(defpackage :glx
  (:use #:cl #:cffi)
  (:import-from :xlib
   #:drawable #:visual-info)
  (:export
   #:choose-visual
   #:create-context
   #:make-current
   #:swap-buffers
   #:release-context
   #:destroy-context))

(defpackage :cairo
  (:use #:cl #:cffi)
  (:export
   #:context-create #:context-destroy #:with-context
   #:set-source
   #:set-source-rgb #:set-source-rgba
   #:set-source-surface
   #:set-fill-rule
   #:set-line-width #:set-line-cap #:set-line-join
   #:set-dash #:set-miter-limit
   #:scale #:translate #:rotate
   #:move-to #:line-to #:rel-move-to #:rel-line-to
   #:curve-to #:arc #:arc-negative #:rectangle
   #:new-path #:new-sub-path #:close-path
   #:paint #:paint-with-alpha
   #:stroke-path #:stroke-preserve #:fill-path #:fill-preserve
   #:select-font-face
   #:set-font-size
   #:show-text
   #:font-extents
   #:font-extents-ascent #:font-extents-descent #:font-extents-height
   #:font-extents-max-x-advance #:font-extents-max-y-advance
   #:text-extents #:text-extents-slow #:with-text-extents
   #:text-extents-x-bearing #:text-extents-y-bearing
   #:text-extents-width #:text-extents-height
   #:text-extents-x-advance #:text-extents-y-advance
   #:surface-destroy
   #:surface-write-to-png
   #:image-surface-create
   #:image-surface-create-from-png
   #:image-surface-get-width #:image-surface-get-height
   #:pattern-create-linear #:with-pattern-linear
   #:pattern-create-radial #:with-pattern-radial
   #:pattern-add-color-stop-rgb #:pattern-add-color-stop-rgba
   #:pattern-destroy
   #:xlib-surface-create
   #:xlib-surface-set-size))
