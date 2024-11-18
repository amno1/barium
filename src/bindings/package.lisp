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
