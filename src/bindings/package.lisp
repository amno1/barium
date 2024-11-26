;;;; -*- Mode: Lisp; Syntax: ANSI-Common-Lisp; Base: 10; indent-tabs-mode: nil -*-

(defpackage :posix
  (:use #:cl #:cffi)
  (:export
   #:poll))

(defpackage :xlib
  (:use #:cl #:cffi)
  (:export
   ;; types
   #:drawable #:visual-info
   ;; functions
   #:visual-info-decompose
   #:open-display #:close-display #:with-current-display
   #:default-screen #:default-root-window #:default-depth
   #:default-visual #:default-colormap
   #:display-width #:display-height
   #:free
   #:create-window #:destroy-window
   #:map-window #:map-subwindows
   #:unmap-window #:unmap-subwindows
   #:get-geometry #:set-geometry
   #:set-window-background
   #:define-cursor #:undefine-cursor
   #:intern-atom #:get-atom-name
   #:create-font-cursor #:free-cursor
   #:color-red #:color-green #:color-blue
   #:create-colormap
   #:create-gc #:free-gc
   #:draw-line #:draw-lines
   #:draw-rectangle #:fill-rectangle
   #:draw-arc
   #:flush #:sync
   #:event-case
   #:set-input-focus
   #:store-name
   #:set-wm-protocols
   #:client-message-get-protocol-event
   #:lookup-string))

(defpackage :xft
  (:use #:cl #:cffi)
  (:export
   #:list-fonts
   #:list-font-names
   #:font-open-name
   #:font-open-xfld
   #:font-close
   #:text-extents
   #:draw-create
   #:draw-destroy
   #:draw-string
   #:draw-rect))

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
   #:set-source-rgb #:set-source-rgba
   #:set-line-width
   #:set-dash
   #:scale
   #:move-to #:line-to
   #:rectangle
   #:paint #:paint-with-alpha
   #:stroke-path #:stroke-preserve #:fill-path #:fill-preserve
   #:select-font-face
   #:set-font-size
   #:show-text
   #:font-extents
   #:font-extents-ascent #:font-extents-descent #:font-extents-height
   #:font-extents-max-x-advance #:font-extents-max-y-advance
   #:text-extents #:with-text-extents
   #:text-extents-x-bearing #:text-extents-y-bearing
   #:text-extents-width #:text-extents-height
   #:text-extents-x-advance #:text-extents-y-advance
   #:surface-destroy
   #:surface-write-to-png
   #:image-surface-create
   #:xlib-surface-create
   #:xlib-surface-set-size))
