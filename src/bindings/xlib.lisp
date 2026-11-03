;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium.xlib)

(defun our-symbol (sym)
  (find-symbol (symbol-name sym) 'barium.xlib))

(defun charcode-keysym (ch)
  (foreign-enum-keyword 'x-keysym-value ch :errorp nil))

;;;; Functions prefixed with '%' (e.g., %query-tree) have a wrapping
;;;; counterpart without the prefix.  The prefixed symbols should
;;;; never be used externally to this package!

(define-foreign-library xlib
  (:unix (:or "libX11.so.6" "libX11.so"))
  (t (:default "libX11")))
(use-foreign-library xlib)

;;;; Ordering according to the libX11 documentation:
;;;; https://x.org/releases/current/doc/libX11/libX11/libX11.html

;;;; Chapter 1. Introduction to Xlib
;;;; ===============================

;;;; Generic Values and Types
;;;; ------------------------

(defctype xid :unsigned-long)
(defctype window xid)
(defctype font xid)
(defctype drawable xid)
(defctype colormap xid)
(defctype pixmap xid)
(defctype cursor xid)
(defctype gcontext xid)

(defctype x-status :int)

(defcstruct _xdisplay)
(defctype display (:struct _xdisplay))

(defctype visualid :unsigned-long)

(defcstruct visual
  (ext-data :pointer)
  (visual-id visualid)
  (class :int)
  (red-mask :unsigned-long)
  (green-mask :unsigned-long)
  (blue-mask :unsigned-long)
  (bits-per-rgb :int)
  (map-entries :int))

(defcstruct visual-info
  (visual (:pointer (:struct visual)))
  (visual-id visualid)
  (screen :int)
  (depth :int)
  (class :int)
  (red-mask :ulong)
  (green-mask :ulong)
  (blue-mask :ulong)
  (colormap-size :int)
  (bpp :int))

(defun visual-info-decompose (vi)
  (with-foreign-slots ((visual depth) vi (:struct visual-info))
    (values visual depth)))


;;;; Chapter 2. Display Functions
;;;; ============================

;;;; Opening the Display
;;;; -------------------

(defcfun ("XOpenDisplay" %open-display) :pointer
  (display-name :string))

(defun open-display (&optional (display-name (null-pointer)))
  (posix:setlocale posix:LC_CTYPE "")
  ;; Use the input method specified by the XMODIFIERS environment variable
  (set-locale-modifiers "")
  ;; FIXME: only do this once (but at least once per image load, so not at toplevel)
  (set-error-handler (callback x-error-handler))
  (let ((display (%open-display display-name)))
    (when (null-pointer-p display)
      (error "Unable to open display"))
    (select-xkb-map-events display)
    display))

(defmacro with-current-display (dpy-sym &body body)
  `(let* ((*pending-x-errors* nil)
          (*ignored-x-errors* nil)
          (*signal-x-errors-immediately* nil)
          (*xkb-event-base* nil)
          (,dpy-sym (open-display)))
     (unwind-protect
          (progn ,@body)
       (close-display ,dpy-sym))))

(defcfun ("XConnectionNumber" connection-number) :int
  (display-ptr :pointer))

(defcfun ("XDefaultColormap" default-colormap) colormap
  (display-ptr :pointer)
  (screen :int))

(defcfun ("XDefaultDepth" default-depth) :int
  (display-ptr :pointer)
  (screen :int))

;; XListDepths

(defcfun ("XDefaultGC" default-gc) gcontext
  (display-ptr :pointer)
  (screen :int))

(defcfun ("XDefaultRootWindow" default-root-window) window
  (display-ptr :pointer))

;; XDefaultScreenOfDisplay
;; XScreenOfDisplay

(defcfun ("XDefaultScreen" default-screen) :int
  (display-ptr :pointer))

(defcfun ("XDefaultVisual" default-visual) (:pointer (:struct visual))
  (display-ptr :pointer)
  (screen :int))

(defcfun ("XDisplayCells" display-cells) :int
  (display-ptr :pointer)
  (screen :int))

(defcfun ("XDisplayPlanes" display-planes) :int
  (display-ptr :pointer)
  (screen :int))

;; XDisplayString

(defcfun ("XExtendedMaxRequestSize" extended-max-request-size) :long
  (display-ptr :pointer))

(defcfun ("XMaxRequestSize" max-request-size) :long
  (display-ptr :pointer))

;; XLastKnownRequestProcessed

(defcfun ("XNextRequest" next-request) :unsigned-long
  (display-ptr :pointer))

;; XProtocolVersion
;; XProtocolRevision
;; XQLength

(defcfun ("XRootWindow" root-window) :int
  (display-ptr :pointer)
  (screen :int))

(defcfun ("XScreenCount" screen-count) :int
  (display-ptr :pointer))

;; XServerVendor
;; XVendorRelease

;;;; Image Format Functions and Macros
;;;; ---------------------------------

(defcstruct x-pixmap-format-values
  (depth :int)
  (bits-per-pixel :int)
  (scanline-pad :int))

;; XListPixmapFormats

(defcfun ("XImageByteOrder" image-byte-order) :int
  (display-ptr :pointer))

(defcfun ("XBitmapUnit" bitmap-unit) :int
  (display-ptr :pointer))

(defcfun ("XBitmapBitOrder" bitmap-bit-order) :int
  (display-ptr :pointer))

(defcfun ("XBitmapPad" bitmap-pad) :int
  (display-ptr :pointer))

(defcfun ("XDisplayHeight" display-height) :int
  (display-ptr :pointer)
  (screen :int))

(defcfun ("XDisplayHeightMM" display-height-mm) :int
  (display-ptr :pointer)
  (screen :int))

(defcfun ("XDisplayWidth" display-width) :int
  (display-ptr :pointer)
  (screen :int))

(defcfun ("XDisplayWidthMM" display-width-mm) :int
  (display-ptr :pointer)
  (screen :int))

;;;; Screen Information Macros
;;;; -------------------------

;; TODO none of these are implemented for now,
;; as they seem to be redundant with those above.

;;;; Generating a NoOperation Protocol Request
;;;; -----------------------------------------

(defcfun ("XNoOp" no-op) :int
  (display-ptr :pointer))

;;;; Freeing Client-Created Data
;;;; ---------------------------

(defcfun ("XFree" free) :int
  (data :pointer))

;;;; Closing the Display
;;;; -------------------

(defcfun ("XCloseDisplay" close-display) :int
  (display-ptr :pointer))

(defcfun ("XSetCloseDownMode" set-close-down-mode) :int
  (display-ptr :pointer)
  (close-mode :int))

;;;; Using Xlib with Threads
;;;; -----------------------

(defcfun ("XInitThreads" init-threads) x-status)

(defcfun ("XLockDisplay" lock-display) :void
  (display-ptr :pointer))

(defcfun ("XUnlockDisplay" unlock-display) :void
  (display-ptr :pointer))

;;;; Using Internal Connections
;;;; --------------------------

(defctype watch-proc :pointer)

(defcfun ("XAddConnectionWatch" add-connection-watch) x-status
  (display :pointer)
  (procedure watch-proc)
  (client-data :pointer))

(defcfun ("XRemoveConnectionWatch" remove-connection-watch) x-status
  (display :pointer)
  (procedure watch-proc)
  (client-data :pointer))

(defcfun ("XProcessInternalConnection" process-internal-connection) :void
  (display :pointer)
  (fd :int))

;; XInternalConnectionNumbers

;;;; Chapter 3. Window Functions
;;;; ===========================

;;;; Visual Types
;;;; ------------

(defcfun ("XVisualIDFromVisual" visual-id-from-visual) visualid
  (visual (:pointer (:struct visual))))

;;;; Window Attributes
;;;; -----------------

(defcenum (x-window-class :int)
  (:copy-from-parent 0)
  (:input-output 1)
  (:input-only 2))

(defcstruct x-window-attributes
  ;; FIXME: figure out better types for fields that are enums/bits
  (x :int) (y :int)
  (width :int) (height :int)
  (depth :int)
  (visual (:pointer (:struct visual)))
  (root window)
  (class :int)
  (bit-gravity :int)
  (win-gravity :int)
  (backing-store :int)
  (backing-planes :unsigned-long)
  (backing-pixel :unsigned-long)
  (save-under :boolean)
  (colormap colormap)
  (map-installed :boolean)
  (map-state :int)
  (all-event-masks :long)
  (your-event-mask :long)
  (override-redirect :boolean)
  (screen :pointer))

(defbitfield x-window-attributes-flags
  (:cw-back-pixmap       #x0001)
  :cw-back-pixel
  :cw-border-pixmap
  :cw-border-pixel
  :cw-bit-gravity
  :cw-win-gravity
  :cw-backing-store
  :cw-backing-planes
  :cw-backing-pixel
  :cw-override-redirect
  :cw-save-under
  :cw-event-mask
  :cw-dont-propagate
  :cw-colormap
  :cw-cursor)

(defcstruct set-window-attributes
  (bg-pixmap pixmap)
  (bg-pixel :unsigned-long)
  (border-pixmap pixmap)
  (border-pixel :unsigned-long)
  (bit-gravity :int)
  (win-gravity :int)
  (backing-store :int)
  (backing-planes :unsigned-long)
  (backing-pixel :unsigned-long)
  (save-under :boolean)
  (event-mask :long)
  (do-not-propagate-mask :long)
  (override-redirect :boolean)
  (cmap colormap)
  (curs cursor))

;;;; Creating Windows
;;;; ----------------

(defcfun ("XCreateWindow" %create-window) window
  (display-ptr :pointer)
  (parent window)
  (x :int) (y :int)
  (width :int) (height :int)
  (border-width :int)
  (depth :int)
  (win-class x-window-class)
  (visual :pointer)
  (value-mask x-window-attributes-flags)
  (attributes (:pointer (:struct set-window-attributes))))

(defun create-window (dpy parent x y width height backing-pixel
                      border-width border-color depth visual colormap
                      ovr-redirect event-flags)
  (with-foreign-object (win-attrs '(:struct set-window-attributes))
    (with-foreign-slots ((cmap override-redirect event-mask bg-pixel border-pixel)
                         win-attrs (:struct set-window-attributes))
      (let ((attr-flags (list :cw-colormap :cw-override-redirect :cw-event-mask
                                           :cw-border-pixel)))
        (setf cmap colormap
              override-redirect ovr-redirect
              event-mask (foreign-bitfield-value 'x-event-mask-flags event-flags)
              border-pixel border-color)
        (when backing-pixel
          (setf bg-pixel backing-pixel
                attr-flags (cons :cw-back-pixel attr-flags)))
        (%create-window
         dpy parent x y width height border-width
         depth :input-output visual attr-flags win-attrs)))))

(defcfun ("XCreateSimpleWindow" create-simple-window) window
  (display-ptr :pointer)
  (parent window)
  (x :int) (y :int)
  (width :int) (height :int)
  (border-width :int)
  (background :int))

;;;; Destroying Windows
;;;; ------------------

(defcfun ("XDestroyWindow" destroy-window) :int
  (display-ptr :pointer)
  (win window))

(defcfun ("XDestroySubwindows" destroy-subwindows) :int
  (display-ptr :pointer)
  (win window))

;;;; Mapping Windows
;;;; ---------------

(defcfun ("XMapWindow" map-window) :int
  (display-ptr :pointer)
  (win window))

(defcfun ("XMapRaised" map-raised) :int
  (display-ptr :pointer)
  (win window))

(defcfun ("XMapSubwindows" map-subwindows) :int
  (display-ptr :pointer)
  (win window))

;;;; Unmapping Windows
;;;; -----------------

(defcfun ("XUnmapWindow" unmap-window) :int
  (display-ptr :pointer)
  (win window))

(defcfun ("XUnmapSubwindows" unmap-subwindows) :int
  (display-ptr :pointer)
  (win window))

;;;; Configuring Windows
;;;; -------------------

(defbitfield x-window-configure-flags
  :cw-x
  :cw-y
  :cw-width
  :cw-height
  :cw-border-width
  :cw-sibling
  :cw-stack-mode)

(defcstruct x-window-changes
  (x :int)
  (y :int)
  (width :int)
  (height :int)
  (border-width :int)
  (sibling window)
  (stack-mode :int))

(defcfun ("XConfigureWindow" %configure-window) :int
  (display-ptr :pointer)
  (win window)
  (value-mask x-window-configure-flags)
  (values (:pointer (:struct x-window-changes))))

(defun set-geometry (dpy win new-x new-y new-width new-height)
  (with-foreign-object (changes '(:struct x-window-changes))
    (with-foreign-slots ((x y width height) changes (:struct x-window-changes))
      (setf x new-x y new-y width new-width height new-height)
      (%configure-window dpy win (list :cw-x :cw-y :cw-width :cw-height)
                         changes))))

(defcfun ("XMoveWindow" move-window) :int
  (display-ptr :pointer)
  (win window)
  (x :int)
  (y :int))

(defcfun ("XResizeWindow" resize-window) :int
  (display-ptr :pointer)
  (win window)
  (width :int)
  (height :int))

(defcfun ("XMoveResizeWindow" move-resize-window) :int
  (display-ptr :pointer)
  (win window)
  (x :int)
  (y :int)
  (width :int)
  (height :int))

(defcfun ("XSetWindowBorderWidth" set-window-border-width) :int
  (display-ptr :pointer)
  (win window)
  (width :int))

;;;; Changing Window Stacking Order
;;;; ------------------------------

(defcfun ("XRaiseWindow" raise-window) :int
  (display-ptr :pointer)
  (win window))

(defcfun ("XLowerWindow" lower-window) :int
  (display-ptr :pointer)
  (win window))

(defcfun ("XCirculateSubwindows" circulate-subwindows) :int
  (display-ptr :pointer)
  (win window)
  (direction :int))

(defcfun ("XCirculateSubwindowsUp" circulate-subwindows-up) :int
  (display-ptr :pointer)
  (win window))

(defcfun ("XCirculateSubwindowsDown" circulate-subwindows-down) :int
  (display-ptr :pointer)
  (win window))

;; XRestackWindows

;;;; Changing Window Attributes
;;;; --------------------------

(defcfun ("XChangeWindowAttributes" change-window-attributes) :int
  (display-ptr :pointer)
  (win window)
  (value-mask x-window-attributes-flags)
  (values (:pointer (:struct set-window-attributes))))

(defun set-window-background (dpy win background)
  (with-foreign-object (win-attrs '(:struct set-window-attributes))
    (with-foreign-slots ((bg-pixel) win-attrs (:struct set-window-attributes))
      (setf bg-pixel background)
      (change-window-attributes dpy win '(:cw-back-pixel) win-attrs))))

(defcfun ("XSetWindowBorder" set-window-border) :int
  (display-ptr :pointer)
  (win window)
  (border-pixel :unsigned-long))

(defcfun ("XSetWindowBorderPixmap" set-window-border-pixmap) :int
  (display-ptr :pointer)
  (win window)
  (border-pixmap pixmap))

(defcfun ("XSetWindowColormap" set-window-colormap) :int
  (display-ptr :pointer)
  (win window)
  (cmap colormap))

(defcfun ("XDefineCursor" define-cursor) :int
  (display-ptr :pointer)
  (win window)
  (cursor cursor))

(defcfun ("XUndefineCursor" undefine-cursor) :int
  (display-ptr :pointer)
  (win window))

;;;; Chapter 4. Window Information Functions
;;;; =======================================

;;;; Obtaining Window Information
;;;; ----------------------------

(defcfun ("XQueryTree" %query-tree) x-status
  (display-ptr :pointer)
  (window window)
  (root-return (:pointer window))
  (parent-return (:pointer window))
  (children-return (:pointer (:pointer window)))
  (n-children-return (:pointer :unsigned-int)))

(defun query-tree (dpy win)
  (with-foreign-objects ((root 'window)
                         (parent 'window)
                         (children :pointer)
                         (n-children :unsigned-int))
    (%query-tree dpy win root parent children n-children)
    (let* ((n (mem-ref n-children :unsigned-int))
           (cp (mem-ref children '(:pointer window))))
      (prog1
        (list :root (mem-ref root 'window)
              :parent (mem-ref parent 'window)
              :children (loop for i from 0 to (1- n)
                              collect (mem-aref cp 'window i))
              :n-children n)
        (unless (null-pointer-p cp)
          (free cp))))))

(defcfun ("XGetWindowAttributes" %get-window-attributes) x-status
  (display :pointer)
  (window window)
  (window-attributes-return (:pointer (:struct x-window-attributes))))

(defun get-window-attributes (display win)
  (with-foreign-object (attr '(:struct x-window-attributes))
    (%get-window-attributes display win attr)
    (mem-aref attr '(:struct x-window-attributes))))

(defcfun ("XGetGeometry" %get-geometry) x-status
  (display-ptr :pointer)
  (d drawable)
  (root-return :pointer)
  (x-return :pointer)
  (y-return :pointer)
  (width-return :pointer)
  (height-return :pointer)
  (border-width-return :pointer)
  (depth-return :pointer))

(defun get-geometry (dpy win)
  (with-foreign-objects ((root 'window) (x :int) (y :int)
                         (width :unsigned-int) (height :unsigned-int)
                         (border-width :unsigned-int) (depth :unsigned-int))
    (%get-geometry dpy win root x y width height border-width depth)
    (list :root (mem-ref root 'window)
          :x (mem-ref x :int) :y (mem-ref y :int)
          :width (mem-ref width :unsigned-int)
          :height (mem-ref height :unsigned-int)
          :border-width (mem-ref border-width :unsigned-int)
          :depth (mem-ref depth :unsigned-int))))


;;;; Translating Screen Coordinates
;;;; ------------------------------

(defcfun ("XTranslateCoordinates" %translate-coordinates) :int
  (display-ptr :pointer)
  (src-w window)
  (dest-w window)
  (src-x :int)
  (src-y :int)
  (dest-x-return (:pointer :int))
  (dest-y-return (:pointer :int))
  (child-return (:pointer window)))

(defun translate-coordinates (dpy src-w dest-w src-x src-y)
  (with-foreign-objects ((x :int) (y :int) (child 'window))
    (%translate-coordinates dpy src-w dest-w src-x src-y x y child)
    (list :x (mem-ref x :int)
          :y (mem-ref y :int)
          :child (mem-ref child 'window))))

(defcfun ("XQueryPointer" %query-pointer) :int
  (display-ptr :pointer)
  (win window)
  (root-return (:pointer window))
  (child-return (:pointer window))
  (root-x-return (:pointer :int))
  (root-y-return (:pointer :int))
  (win-x-return (:pointer :int))
  (win-y-return (:pointer :int))
  (mask-return (:pointer :unsigned-int)))

(defun query-pointer (dpy win)
  (with-foreign-objects ((root 'window) (child 'window)
                         (rx :int) (ry :int) (wx :int) (wy :int)
                         (mask :unsigned-int))
    (%query-pointer dpy win root child rx ry wx wy mask)
    (list :root (mem-ref root 'window)
          :child (mem-ref child 'window)
          :root-x (mem-ref rx :int)
          :root-y (mem-ref ry :int)
          :win-x (mem-ref wx :int)
          :win-y (mem-ref wy :int)
          :mask (mem-ref mask :unsigned-int))))

;;;; Properties and Atoms
;;;; --------------------

(defctype x-atom :unsigned-long)

(defcfun ("XInternAtom" intern-atom) x-atom
  (display-ptr :pointer)
  (atom-name :string)
  (only-if-exists :boolean))

;; XInternAtoms

(defcfun ("XGetAtomName" %get-atom-name) :pointer
  (display-ptr :pointer)
  (atom x-atom))

(defun get-atom-name (display-ptr atom)
  (let ((p (%get-atom-name display-ptr atom)))
    (prog1 (foreign-string-to-lisp p)
      (free p))))

;; XGetAtomNames

;;;; Obtaining and Changing Window Properties
;;;; ----------------------------------------

(defcfun ("XGetWindowProperty" %get-window-property) :int
  (display-ptr :pointer)
  (win window)
  (property x-atom)
  (long-offset :long)
  (long-length :long)
  (delete :boolean)
  (req-type x-atom)
  (actual-type-return (:pointer x-atom))
  (actual-format-return (:pointer :int))
  (n-items-return (:pointer :unsigned-long))
  (bytes-after-return (:pointer :unsigned-long))
  (prop-return :pointer))

(defun get-window-property (dpy win property offset length delete req-type)
  "Return the property as a plist. A property that does not exist yields
:type 0 and :format 0 with empty :data; so does a failed request (the X
error itself is reported via the error handler)."
  (with-foreign-objects ((%type 'x-atom)
                         (%format :int)
                         (%n-items :unsigned-long)
                         (%bytes-after :unsigned-long)
                         (%prop :pointer)
                         (prop :pointer))
    (setf (mem-ref %prop :pointer) (null-pointer))
    (let* ((success (zerop (%get-window-property
                            dpy win property offset length delete req-type
                            %type %format %n-items %bytes-after %prop)))
           (type (if success (mem-ref %type 'x-atom) 0))
           (format (if success (mem-ref %format :int) 0))
           (n-items (if success (mem-ref %n-items :unsigned-long) 0))
           (bytes-after (if success (mem-ref %bytes-after :unsigned-long) 0))
           (prop (mem-ref %prop :pointer))
           ;; N.B.: Xlib returns format 32 data as an array of C longs,
           ;; which are 64 bits wide on LP64 platforms.
           (cffi-type (ecase format
                        (0 nil)
                        (8 :uint8)
                        (16 :uint16)
                        (32 :ulong)))
           (data (make-array n-items
                             :element-type `(unsigned-byte ,(max 8 format)))))
      (loop for i from 0 below n-items do
        (setf (aref data i) (ldb (byte format 0) (mem-aref prop cffi-type i))))
      (prog1 (list :type type
                   :format format
                   :n-items n-items
                   :bytes-after bytes-after
                   :data data)
        (unless (null-pointer-p prop)
          (free prop))))))

(defcfun ("XListProperties" %list-properties) (:pointer x-atom)
  (display-ptr :pointer)
  (win window)
  (num-prop-return (:pointer :int)))

(defun list-properties (dpy win)
  (with-foreign-objects ((pn :int))
    (let* ((pas (%list-properties dpy win pn))
           (n-props (mem-ref pn :int)))
      (prog1
          (loop for i from 0 below n-props
                collect (mem-aref pas 'x-atom i))
        (unless (null-pointer-p pas)
          (free pas))))))

(defcenum (x-prop-mode :int)
  (:prop-mode-replace 0)
  (:prop-mode-prepend 1)
  (:prop-mode-append 2))

(defcfun ("XChangeProperty" %change-property) :int
  (display-ptr :pointer)
  (win window)
  (property x-atom)
  (type x-atom)
  (format :int)
  (mode x-prop-mode)
  (data :pointer)
  (n-elements :int))

(defun change-property (dpy win property type format mode data)
  ;; N.B.: Xlib expects format 32 data as an array of C longs,
  ;; which are 64 bits wide on LP64 platforms.
  (let ((array-type (ecase format
                      (8 :uint8)
                      (16 :uint16)
                      (32 :ulong))))
    (with-foreign-object (array array-type (length data))
      (loop for i from 0 below (length data) do
        (setf (mem-aref array array-type i) (aref data i)))
      (%change-property dpy win property type format mode array (length data)))))

;; XRotateWindowProperties

(defcfun ("XDeleteProperty" delete-property) :int
  (display-ptr :pointer)
  (win window)
  (property x-atom))

;;;; Selections
;;;; ----------

(defctype x-time :unsigned-long)

(defcfun ("XSetSelectionOwner" set-selection-owner) :int
  (display-ptr :pointer)
  (selection x-atom)
  (win window)
  (time x-time))

(defcfun ("XGetSelectionOwner" get-selection-owner) window
  (display-ptr :pointer)
  (selection x-atom))

(defcfun ("XConvertSelection" convert-selection) :int
  (display-ptr :pointer)
  (selection x-atom)
  (target x-atom)
  (property x-atom)
  (requestor window)
  (time x-time))

;;;; Chapter 5. Pixmap and Cursor Functions
;;;; ======================================

;;;; Creating and Freeing Pixmaps
;;;; ----------------------------

(defcfun ("XCreatePixmap" create-pixmap) pixmap
  (display-ptr :pointer)
  (d drawable)
  (width :uint)
  (height :uint)
  (depth :uint))

(defcfun ("XFreePixmap" free-pixmap) :int
  (display-ptr :pointer)
  (p pixmap))


;;;; Creating, Recoloring, and Freeing Cursors
;;;; -----------------------------------------

(defcfun ("XCreateFontCursor" create-font-cursor) cursor
  (display-ptr :pointer)
  (shape x-cursor-shape))

(defcfun ("XFreeCursor" free-cursor) :int
  (display-ptr :pointer) (cursor cursor))


;;;; Chapter 6. Color Management Functions
;;;; =====================================

;;;; Creating, Copying and Destroying Colormaps
;;;; ------------------------------------------

(defcenum (x-alloc :int)
  (:alloc-none)
  (:alloc-all))

(defcfun ("XCreateColormap" create-colormap) colormap
  (display-ptr :pointer)
  (win window)
  (visual-ptr :pointer)
  (alloc x-alloc))

(defcfun ("XFreeColormap" free-colormap) :int
  (display-ptr :pointer)
  (cmap colormap))


;;;; Chapter 7. Graphics Context Functions
;;;; =====================================

;;;; Manipulating Graphics Context/State
;;;; -----------------------------------

;;;; Chapter 8. Graphics Functions
;;;; =============================

;;;; Drawing Points, Lines, Rectangles, and Arcs
;;;; -------------------------------------------

;;;; Filling Areas
;;;; -------------

;;;; Chapter 9. Window and Session Manager Functions
;;;; ===============================================

;;;; Changing the Parent of a Window
;;;; -------------------------------

(defcfun ("XReparentWindow" reparent-window) :void
  (display :pointer)
  (window window)
  (parent window)
  (x :int)
  (y :int))


;;;; Chapter 10. Events
;;;; ==================

(defbitfield x-event-mask-flags
  (:no-event-mask       #x0000)
  (:key-press-mask      #x0001)
  :key-release-mask
  :button-press-mask
  :button-release-mask
  :enter-window-mask
  :leave-window-mask
  :pointer-motion-mask
  :pointer-motion-hint-mask
  :button1-motion-mask
  :button2-motion-mask
  :button3-motion-mask
  :button4-motion-mask
  :button5-motion-mask
  :button-motion-mask
  :keymap-state-mask
  :exposure-mask
  :visibility-change-mask
  :structure-notify-mask
  :resize-redirect-mask
  :substructure-notify-mask
  :substructure-redirect-mask
  :focus-change-mask
  :property-change-mask
  :colormap-change-mask
  :owner-grab-buttons-mask)

(defcenum x-event-name
  (:key-press 2)
  :key-release
  :button-press
  :button-release
  :motion-notify
  :enter-notify
  :leave-notify
  :focus-in
  :focus-out
  :keymap-notify
  :expose
  :graphics-expose
  :no-expose
  :visibility-notify
  :create-notify
  :destroy-notify
  :unmap-notify
  :map-notify
  :map-request
  :reparent-notify
  :configure-notify
  :configure-request
  :gravity-notify
  :resize-request
  :circulate-notify
  :circulate-request
  :property-notify
  :selection-clear
  :selection-request
  :selection-notify
  :colormap-notify
  :client-message
  :mapping-notify
  :generic-event
  (:last-event 36))

(defbitfield (x-kb-state :unsigned-int)
  (:shift           #x0001)
  (:lock            #x0002)
  (:control         #x0004)
  (:alt             #x0008)
  (:mod2            #x0010)
  (:mod3            #x0020)
  (:mod4            #x0040)
  (:mod5            #x0080)
  (:button1         #x0100)
  (:button2         #x0200)
  (:button3         #x0400)
  (:button4         #x0800)
  (:button5         #x1000))

(defcstruct x-key-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (win window)
  (root window)
  (subwin window)
  (time x-time)
  (x :int) (y :int)
  (x-root :int) (y-root :int)
  (state x-kb-state)
  (keycode :unsigned-int)
  (same-screen :boolean))

(defctype x-key-pressed-event (:struct x-key-event))
(defctype x-key-released-event (:struct x-key-event))

(defcstruct x-button-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (win window)
  (root window)
  (subwin window)
  (time x-time)
  (x :int) (y :int)
  (x-root :int) (y-root :int)
  (state x-kb-state)
  (button :unsigned-int)
  (same-screen :boolean))

(defctype x-button-pressed-event (:struct x-button-event))
(defctype x-button-released-event (:struct x-button-event))

(defcstruct x-motion-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (win window)
  (root window)
  (subwin window)
  (time x-time)
  (x :int) (y :int)
  (x-root :int) (y-root :int)
  (state x-kb-state)
  (is-hint :char)
  (same-screen :boolean))

(defctype x-pointer-moved-event (:struct x-motion-event))

(defcstruct x-crossing-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (win window)
  (root window)
  (subwin window)
  (time x-time)
  (x :int) (y :int)
  (x-root :int) (y-root :int)
  (mode :int)
  (detail :int)
  (same-screen :boolean)
  (focus :boolean)
  (state x-kb-state))

(defctype x-enter-window-event (:struct x-crossing-event))
(defctype x-leave-window-event (:struct x-crossing-event))

(defcunion x-client-message-event-data
  (b :char :count 20)
  (s :short :count 10)
  (l :long :count 5))

(defcstruct x-client-message-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (win window)
  (message-type x-atom)
  (format :int)
  (data (:union x-client-message-event-data)))

(defcstruct x-expose-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (win window)
  (x :int) (y :int)
  (width :int) (height :int)
  (count :int))

(defcstruct x-graphics-expose-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (win window)
  (x :int) (y :int)
  (width :int) (height :int)
  (count :int)
  (major-code :int) (minor-code :int))

(defcstruct x-no-expose-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (win window)
  (major-code :int) (minor-code :int))

(defcstruct x-configure-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (event window)
  (win window)
  (x :int) (y :int)
  (width :int) (height :int)
  (border-width :int)
  (above window)
  (override-redirect :boolean))

(defcstruct x-configure-request-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (parent window)
  (win window)
  (x :int) (y :int)
  (width :int) (height :int)
  (border-width :int)
  (above window)
  (detail :int)
  (value-mask :unsigned-long))

(defcstruct x-circulate-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (event window)
  (win window)
  (place :int))

(defcstruct x-circulate-request-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (parent window)
  (win window)
  (place :int))

(defcenum (x-property-event-state :int)
  (:property-new-value 0)
  (:property-delete 1))

(defcstruct x-property-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (win window)
  (atom x-atom)
  (time x-time)
  (state x-property-event-state))

(defcstruct x-selection-clear-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (win window)
  (selection x-atom)
  (time x-time))

(defcstruct x-selection-request-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (owner window)
  (requestor window)
  (selection x-atom)
  (target x-atom)
  (property x-atom)
  (time x-time))

(defcstruct x-selection-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (requestor window)
  (selection x-atom)
  (target x-atom)
  (property x-atom)
  (time x-time))

(defcstruct x-colormap-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (win window)
  (cmap colormap)
  (new :boolean)
  (state :int))

(defcstruct x-mapping-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (win window)
  (request :int)
  (first-keycode :int)
  (count :int))

(defcstruct x-gravity-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (event window)
  (win window)
  (x :int) (y :int))

(defcstruct x-resize-request-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (win window)
  (width :int) (height :int))

(defcstruct x-map-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (event window)
  (win window)
  (override-redirect :boolean))

(defcstruct x-unmap-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (event window)
  (win window)
  (from-configure :boolean))

(defcstruct x-map-request-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (parent window)
  (win window))

(defcenum visibility-state
  (:unobscured 0)
  (:partially-obscured 1)
  (:fully-obscured 2))

(defcstruct x-visibility-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (win window)
  (state visibility-state))

(defcenum notify-mode
  (:notify-normal 0)
  (:notify-grab 1)
  (:notify-ungrab 2)
  (:notify-while-grabbed 3))

(defcenum notify-detail
  (:notify-ancestor 0)
  (:notify-virtual 1)
  (:notify-inferior 2)
  (:notify-nonlinear 3)
  (:notify-nonlinear-virtual 4)
  (:notify-pointer 5)
  (:notify-pointer-root 6)
  (:notify-detail-none 7))

(defcstruct x-focus-change-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (win window)
  (mode notify-mode)
  (detail notify-detail))

(defctype x-focus-in-event (:struct x-focus-change-event))
(defctype x-focus-out-event (:struct x-focus-change-event))

(defcstruct x-keymap-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (win window)
  (key-vector :char :count 32))

(defcstruct x-create-window-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (parent window)
  (win window)
  (x :int)
  (y :int)
  (width :int)
  (height :int)
  (border-width :int)
  (override-redirect :boolean))

(defcstruct x-destroy-window-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (event window)
  (win window))

(defcstruct x-reparent-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (event window)
  (win window)
  (parent window)
  (x :int)
  (y :int)
  (override-redirect :boolean))

(defcstruct x-generic-event
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (extension :int)
  (evtype :int))

(defcstruct x-generic-event-cookie
  (type :int)
  (serial :unsigned-long)
  (send-event :boolean)
  (display-ptr :pointer)
  (extension :int)
  (evtype :int)
  (cookie :unsigned-int)
  (data :pointer))

(defcunion x-event
  (type :int)
  (pad :long :count 24))

(defcstruct x-compose-status
  (compose-ptr :pointer) (chars-matched :int))

(defctype x-queued-mode :int)


;;;; Chapter 11. Event Handling Functions
;;;; ====================================

;;;; Selecting Events
;;;; ----------------

(defcfun ("XSelectInput" %select-input) :void
  (display :pointer)
  (window window)
  (event-mask x-event-mask-flags))

(defun select-input (dpy win event-flags)
  (%select-input dpy win
                 (foreign-bitfield-value 'x-event-mask-flags event-flags)))

;;;; Handling the Output Buffer
;;;; --------------------------

(defcfun ("XFlush" flush) :int
  (display-ptr :pointer))

(defcfun ("XSync" sync) :int
  (display-ptr :pointer)
  (discard :boolean))

;;;; Event Queue Management
;;;; ----------------------

(defcfun ("XEventsQueued" events-queued) :int
  (display-ptr :pointer)
  (mode x-queued-mode))

(defcfun ("XPending" %pending) :int
  (display-ptr :pointer))

(defun pending (display-ptr)
  (not (zerop (%pending display-ptr))))

;;;; Manipulating the Event Queue
;;;; ----------------------------

(defcfun ("XNextEvent" next-event) :int
  (display-ptr :pointer)
  (evt (:pointer (:union x-event))))

(defcfun ("XPeekEvent" peek-event) :int
  (display-ptr :pointer)
  (evt (:pointer (:union x-event))))

(defcfun ("XWindowEvent" %window-event) :int
  (display-ptr :pointer)
  (win window)
  (event-mask :long)
  (evt (:pointer (:union x-event))))

(defun get-server-time (dpy win property type)
  "Obtain the current X server time by appending zero-length data to
`property' (of type `type') on `win', and waiting for the resulting
PropertyNotify event. The caller must select :property-change-mask on `win'."
  (with-foreign-objects ((evt '(:union x-event)) (data :uint8))
    (%change-property dpy win property type 8 :prop-mode-append data 0)
    (%window-event dpy win (foreign-bitfield-value 'x-event-mask-flags
                                                   '(:property-change-mask))
                   evt)
    (foreign-slot-value evt '(:struct x-property-event) 'time)))

(defcfun ("XGetEventData" get-event-data) :boolean
  (display-ptr :pointer)
  (cookie (:pointer (:struct x-generic-event-cookie))))

(defcfun ("XFreeEventData" free-event-data) :void
  (display-ptr :pointer)
  (cookie (:pointer (:struct x-generic-event-cookie))))

(defun event-type-to-struct (type)
  (case type
    (:button-press 'x-button-event)
    (:button-release 'x-button-event)
    (:circulate-notify 'x-circulate-event)
    (:circulate-request 'x-circulate-request-event)
    (:client-message 'x-client-message-event)
    (:colormap-notify 'x-colormap-event)
    (:configure-notify 'x-configure-event)
    (:configure-request 'x-configure-request-event)
    (:create-notify 'x-create-window-event)
    (:destroy-notify 'x-destroy-window-event)
    (:enter-notify 'x-crossing-event)
    (:expose 'x-expose-event)
    (:focus-in 'x-focus-change-event)
    (:focus-out 'x-focus-change-event)
    (:graphics-expose 'x-graphics-expose-event)
    (:gravity-notify 'x-gravity-event)
    (:key-press 'x-key-event)
    (:key-release 'x-key-event)
    (:keymap-notify 'x-keymap-event)
    (:leave-notify 'x-crossing-event)
    (:map-notify 'x-map-event)
    (:map-request 'x-map-request-event)
    (:mapping-notify 'x-mapping-event)
    (:motion-notify 'x-motion-event)
    (:no-expose 'x-no-expose-event)
    (:property-notify 'x-property-event)
    (:reparent-notify 'x-reparent-event)
    (:resize-request 'x-resize-request-event)
    (:selection-clear 'x-selection-clear-event)
    (:selection-notify 'x-selection-event)
    (:selection-request 'x-selection-request-event)
    (:unmap-notify 'x-unmap-event)
    (:visibility-notify 'x-visibility-event)
    (t (error (format nil "No struct for type: ~s" type)))))

(defmacro event-case ((dpy evt-sym) &body body)
  `(with-foreign-object (,evt-sym '(:union x-event))
     (when (and (pending ,dpy)
                (progn (next-event ,dpy ,evt-sym)
                       (refresh-keyboard-mapping-on-xkb-event ,evt-sym)
                       t)
                ;; N.B.: events consumed by an input method (key events as
                ;; well as its protocol messages) must not be dispatched.
                (not (filter-event ,evt-sym 0)))
       (with-foreign-slots ((type) ,evt-sym (:union x-event))
         (case (foreign-enum-keyword 'x-event-name type :errorp nil)
           ,@(loop for c in body collect
               (destructuring-bind (typ bindings &body b) c
                 (let* ((struct (event-type-to-struct typ))
                        (our-bindings (mapcar #'our-symbol bindings))
                        (let-pairs (mapcar #'list bindings our-bindings)))
                   `(,typ
                     (with-foreign-slots (,our-bindings ,evt-sym (:struct ,struct))
                       (let ,let-pairs
                         ,@b)))))))))))

;;;; Sending Events to Other Applications
;;;; ------------------------------------

(defcfun ("XSendEvent" send-event) :int
  (display-ptr :pointer)
  (win window)
  (propogate :boolean)
  (event-mask :long)
  (event-send :pointer))

(defun send-selection-notify (dpy prop req sel tgt ts)
  (with-foreign-object (xsn '(:struct x-selection-event))
    (with-foreign-slots ((type property display-ptr requestor selection
                               target time)
                              xsn (:struct x-selection-event))
      (setf type (cffi:foreign-enum-value 'x-event-name :selection-notify)
            property prop
            display-ptr dpy
            requestor req
            selection sel
            target tgt
            time ts)
      (send-event dpy requestor nil 0 xsn)
      (flush dpy))))


;;;; Handling Protocol Errors
;;;; ------------------------

(defconstant +status-success+ 0)
(defconstant +status-bad-request+ 1)
(defconstant +status-bad-value+ 2)
(defconstant +status-bad-window+ 3)
(defconstant +status-bad-match+ 8)
;; bad-pixmap bad-atom bad-cursor bad-font bad-match bad-drawable bad-access
;; bad-alloc bad-color bad-gc bad-id-choice bad-name bad-length
;; bad-implementation=17

(defcstruct x-error-event
  (type :int)
  (display-ptr :pointer)
  (resource-id xid)
  (serial :unsigned-long)
  (error-code :unsigned-char)
  (request-code :unsigned-char)
  (minor-code :unsigned-char))

(define-condition x-error (error)
  ((code :initarg :code :reader x-error-code)
   (text :initarg :text :reader x-error-text)
   (request-code :initarg :request-code :reader x-error-request-code)
   (minor-code :initarg :minor-code :reader x-error-minor-code)
   (resource-id :initarg :resource-id :reader x-error-resource-id)
   (serial :initarg :serial :reader x-error-serial))
  (:report (lambda (e stream)
             (format stream "X error ~S: ~A, opcode ~S . ~S, resource id ~S, serial ~S"
                     (x-error-code e) (x-error-text e) (x-error-request-code e)
                     (x-error-minor-code e) (x-error-resource-id e)
                     (x-error-serial e)))))

;; X errors recorded by the error handler (most recent first), to be
;; signalled by signal-pending-x-errors.
(defvar *pending-x-errors* nil)

;; Scopes established by with-x-errors-ignored, each a cons of the serial
;; number of the first request in scope and the list of error codes to
;; ignore (nil meaning all).
(defvar *ignored-x-errors* nil)

;; Set in synchronous mode (see synchronize).
(defvar *signal-x-errors-immediately* nil)

(defun x-error-ignored-p (serial code)
  (some #'(lambda (scope)
            (and (>= serial (car scope))
                 (or (null (cdr scope)) (member code (cdr scope)))))
        *ignored-x-errors*))

;; N.B.: Xlib requires the error handler to return; unwinding through Xlib
;; (e.g., by aborting from the debugger) leaves it in an inconsistent state.
;; Hence errors are normally only recorded here, and signalled later from
;; Lisp code via signal-pending-x-errors. Only in synchronous mode, used for
;; debugging, are they signalled right away, so that the backtrace shows the
;; request causing the error.
(defcallback x-error-handler :int
    ((display :pointer)
     (event (:pointer (:struct x-error-event))))
  (declare (ignorable display))
  (with-foreign-slots ((display-ptr serial error-code
                        request-code minor-code resource-id)
                       event (:struct x-error-event))
    (unless (x-error-ignored-p serial error-code)
      (let ((err (make-condition
                  'x-error
                  :code error-code
                  :text (with-foreign-pointer-as-string (m 256)
                          (get-error-text display-ptr error-code m 256))
                  :request-code request-code :minor-code minor-code
                  :resource-id resource-id :serial serial)))
        (if *signal-x-errors-immediately*
            (cerror "Continue." err)
            (push err *pending-x-errors*)))))
  0)

(defun signal-pending-x-errors ()
  "Signal the X errors recorded so far as continuable errors, oldest first."
  (loop while *pending-x-errors* do
    (let ((err (car (last *pending-x-errors*))))
      (setf *pending-x-errors* (butlast *pending-x-errors*))
      (cerror "Continue." err))))

(defmacro with-x-errors-ignored ((dpy &optional codes) &body body)
  "Execute `body', ignoring X errors caused by the requests it makes on `dpy'.
If `codes' (a list of X error codes) is given, only errors with those codes
are ignored."
  (let ((d (gensym "DPY")))
    `(let* ((,d ,dpy)
            (*ignored-x-errors* (cons (cons (next-request ,d) ,codes)
                                      *ignored-x-errors*)))
       ;; N.B.: errors are reported asynchronously; sync so that those caused
       ;; by body are received while still in scope.
       (unwind-protect (progn ,@body)
         (sync ,d nil)))))

(defcfun ("XSynchronize" %synchronize) :pointer
  (display-ptr :pointer)
  (onoff :boolean))

(defun synchronize (dpy onoff)
  "Turn synchronous mode on or off. In synchronous mode, each request waits
for the X server, so that an X error is signalled right away, from within the
request causing it. This slows things down and is meant for debugging."
  (%synchronize dpy onoff)
  (setf *signal-x-errors-immediately* onoff))

(defcfun ("XSetErrorHandler" set-error-handler) :int
  (handler :pointer))

(defcfun ("XGetErrorText" get-error-text) :int
  (display-ptr :pointer)
  (code :int)
  (buffer :pointer)
  (length :int))


;;;; Chapter 12. Input Device Functions
;;;; ==================================

(defcenum (grab-mode :int)
  (:grab-mode-sync 0)
  (:grab-mode-async 1)
  (:sync  0)
  (:async 1))

(defcenum (grab-status :int)
  (:grab-success       0)
  (:already-grabbed    1)
  (:grab-invalid-time  2)
  (:grab-not-viewable  3)
  (:grab-frozen        4))

;;;; Pointer Grabbing
;;;; ----------------

(defcfun ("XGrabPointer" grab-pointer) grab-status
  (display-ptr :pointer)
  (grab-win window)
  (owner-events :boolean)
  (event-mask :unsigned-int)
  (pointer-mode grab-mode)
  (keyboard-mode grab-mode)
  (confine-to window)
  (cursor cursor)
  (time x-time))

(defcfun ("XUngrabPointer" ungrab-pointer) :int
  (display-ptr :pointer)
  (time x-time))

;;;; Keyboard Grabbing
;;;; -----------------

(defcfun ("XGrabKeyboard" grab-keyboard) grab-status
  (display-ptr :pointer)
  (grab-win window)
  (owner-events :boolean)
  (pointer-mode grab-mode)
  (keyboard-mode grab-mode)
  (time x-time))

(defcfun ("XUngrabKeyboard" ungrab-keyboard) :int
  (display-ptr :pointer)
  (time x-time))

;;;; Resuming Event Processing
;;;; -------------------------

;;;; Moving the Pointer
;;;; ------------------

;;;; Controlling Input Focus
;;;; -----------------------

(defcenum (revert-to :int)
  (:none 0)
  (:root 1)
  (:parent 2))

(defcfun ("XSetInputFocus" %set-input-focus) :void
  (display-ptr :pointer)
  (focus window)
  (revert-to revert-to)
  (time x-time))

(defun set-input-focus (display window &optional (ts 0))
  ;; N.B.: BadMatch is generated if the window is not viewable, which cannot
  ;; be reliably known beforehand (e.g., an ancestor may have been unmapped).
  (with-x-errors-ignored (display (list +status-bad-match+))
    (%set-input-focus display window :parent ts)))

(defcfun ("XGetInputFocus" get-input-focus) :void
  (display :pointer)
  (window (:pointer window))
  (revert-to (:pointer :int)))


;;;; Chapter 13. Locales and Internationalized Text Functions
;;;; ========================================================

(defctype xim :pointer)
(defctype xic :pointer)

;;;; Input Methods
;;;; -------------

;; Input Method Functions

(defcfun ("XOpenIM" %open-im) xim
  (display-ptr :pointer)
  (db :pointer)
  (res-name :pointer)
  (res-class :pointer))

(defcfun ("XSetLocaleModifiers" set-locale-modifiers) :string
  (modifier-list :string))

(defun open-im (display)
  (let ((xim (%open-im display (null-pointer) (null-pointer) (null-pointer))))
    (when (null-pointer-p xim)
      ;; N.B.: the input method requested via XMODIFIERS is unavailable
      ;; (e.g., its server is not running); fall back to the built-in one.
      (format *error-output*
              "~&Warning: input method ~S unavailable, using the built-in one.~%"
              (set-locale-modifiers (null-pointer)))
      (set-locale-modifiers "@im=none")
      (setf xim (%open-im display (null-pointer) (null-pointer) (null-pointer))))
    xim))

(defcfun ("XGetIMValues" get-im-values) (:pointer :char)
  (xim xim)
  &rest)

(defctype xim-style :unsigned-long)

(defbitfield xim-style-flags
  (:preedit-area      #x0001)
  (:preedit-callbacks #x0002)
  (:preedit-position  #x0004)
  (:preedit-nothing   #x0008)
  (:preedit-none      #x0010)
  (:status-area       #x0100)
  (:status-callbacks  #x0200)
  (:status-nothing    #x0400)
  (:status-none       #x0800))

(defcstruct xim-styles
  (count :unsigned-short)
  (styles (:pointer xim-style)))

(defun xim-query-input-style (xim)
  (with-foreign-object (ximsp '(:pointer (:struct xim-styles)))
    (get-im-values xim
                   :string "queryInputStyle" :pointer ximsp
                   :pointer (null-pointer))
    (let ((xims (mem-aref ximsp '(:pointer (:struct xim-styles)))))
      (with-foreign-slots ((count styles) xims (:struct xim-styles))
        (prog1
            (loop for i below count
                  collect (cons i (foreign-bitfield-symbols
                                   'xim-style-flags
                                   (mem-aref styles 'xim-style i))))
          (free xims))))))

(defun xim-has-input-style (xim input-style)
  (let ((styles (xim-query-input-style xim)))
    (loop for (idx . s) in styles
          when (equal s input-style)
            return t)))

;; Input Context Functions

(defcfun ("XCreateIC" %create-ic) xic
  (xim xim)
  &rest)

(defun create-ic (xim input-style win)
  (%create-ic xim
              :string "inputStyle" xim-style (foreign-bitfield-value
                                              'xim-style-flags input-style)
              :string "clientWindow" window win
              :string "focusWindow" window win
              :pointer (null-pointer)))

(defcfun ("XDestroyIC" destroy-ic) :void
  (xic xic))

(defcfun ("XSetICFocus" set-ic-focus) :void
  (xic xic))

(defcfun ("XUnsetICFocus" unset-ic-focus) :void
  (xic xic))

;; Event Filtering

(defcfun ("XFilterEvent" filter-event) :boolean
  (evt (:pointer (:union x-event)))
  (win window))

;; Getting Keyboard Input

(defcfun ("XmbLookupString" %xmb-lookup-string) :int
  (xic xic)
  (evt (:pointer (:struct x-key-event)))
  (buffer-return :pointer)
  (bytes-buffer :int)
  (keysym-return :pointer)
  (status-return :pointer))

(defcfun ("Xutf8LookupString" %utf8-lookup-string) :int
  (xic xic)
  (evt (:pointer (:struct x-key-event)))
  (buffer-return :pointer)
  (bytes-buffer :int)
  (keysym-return :pointer)
  (status-return :pointer))

(defconstant +x-buffer-overflow+ -1)

;; N.B.: Xutf8LookupString is used instead of XmbLookupString, as the latter
;; returns the string in the encoding of the current locale, whereas we
;; always decode it as UTF-8.
(defun xmb-lookup-string (xic key-event)
  "Returns the (composed) input string corresponding to a keypress."
  (with-foreign-objects ((keysym :unsigned-long) (status :int))
    (setf (mem-ref keysym :unsigned-long) 0)
    (labels
        ((lookup (size)
           (with-foreign-object (buffer :char (1+ size))
             (let ((len (%utf8-lookup-string xic key-event buffer size
                                             keysym status)))
               ;; N.B.: on overflow, len is the required buffer size, and
               ;; Xlib expects to be called again with the same event.
               (if (= (mem-ref status :int) +x-buffer-overflow+)
                   (lookup len)
                   (progn
                     (setf (mem-aref buffer :char len) 0)
                     (or (ignore-errors (foreign-string-to-lisp buffer))
                         (format nil "decoding error?~s"
                                 (foreign-string-to-lisp
                                  buffer :encoding :latin1)))))))))
      (let ((string (lookup 32))
            (value (mem-ref keysym :unsigned-long)))
        (values (if (zerop (length string)) nil string)
                (or (charcode-keysym value) value))))))

;; XmbLookupString

;;;; Chapter 14. Inter-Client Communication Functions
;;;; ================================================

;;;; Client to Window Manager Communication
;;;; --------------------------------------

(defcfun ("XStoreName" %store-name) :int
  (display-ptr :pointer)
  (win window)
  (name :string))

(defun store-name (display window string)
  (with-foreign-string (s string)
    (%store-name display window s)))

(defcenum (x-bit-gravity :int)
  (:unmap      0)
  (:north-west 1)
  (:north      2)
  (:north-east 3)
  (:west       4)
  (:center     5)
  (:east       6)
  (:south-west 7)
  (:south      8)
  (:south-east 9)
  (:static    10))

(defbitfield (x-size-hints-mask :long)
  (:us-position #x0001)
  :us-size
  :p-position
  :p-size
  :p-min-size
  :p-max-size
  :p-resize-inc
  :p-aspect
  :p-base-size
  :p-win-gravity)

(defcstruct x-size-hints
  (flags x-size-hints-mask)
  (x :int)
  (y :int)
  (width :int)
  (height :int)
  (min-width :int)
  (min-height :int)
  (max-width :int)
  (max-height :int)
  (width-inc :int)
  (height-inc :int)
  (min-aspect-numerator :int)
  (min-aspect-denominator :int)
  (max-aspect-numerator :int)
  (max-aspect-denominator :int)
  (base-width :int)
  (base-height :int)
  (win-gravity x-bit-gravity))

(defstruct size-hints
  x y
  width height
  min-width min-height
  max-width max-height
  width-inc height-inc
  min-aspect-numerator min-aspect-denominator
  max-aspect-numerator max-aspect-denominator
  base-width base-height
  win-gravity)

(defun merge-size-hints (sh &rest args)
  (loop for k in args by #'cddr
        for v in (cdr args) by #'cddr
        do (setf (slot-value sh (our-symbol k)) v))
  sh)

(defcfun ("XGetWMNormalHints" %get-wm-normal-hints) x-status
  (display :pointer)
  (window window)
  (hints (:pointer (:struct x-size-hints)))
  (supplied (:pointer :long)))

(defun get-wm-normal-hints (display window)
  (with-foreign-objects ((hints '(:struct x-size-hints))
                         (%mask 'x-size-hints-mask))
    (%get-wm-normal-hints display window hints %mask)
    (let ((r (make-size-hints))
          (mask (mem-ref %mask 'x-size-hints-mask)))
      (macrolet
          ((set-field (fld)
             `(setf (slot-value r ',fld)
                    (foreign-slot-value hints '(:struct x-size-hints) ',fld)))
           (decode (flag &rest fields)
             `(when (member ,flag mask)
                ,@(loop for field in fields collect `(set-field ,field)))))
        (decode :p-position x y)
        (decode :p-size width height)
        (decode :p-min-size min-width min-height)
        (decode :p-max-size max-width max-height)
        (decode :p-resize-inc width-inc height-inc)
        (decode :p-aspect min-aspect-numerator min-aspect-denominator
                max-aspect-numerator max-aspect-denominator)
        (decode :p-base-size base-width base-height)
        (decode :p-win-gravity win-gravity))
        r)))

(defcfun ("XSetWMNormalHints" %set-wm-normal-hints) :void
  (display :pointer)
  (window window)
  (hints (:pointer (:struct x-size-hints))))

(defun set-wm-normal-hints (display window size-hints)
  (with-foreign-object (hints '(:struct x-size-hints))
    (with-foreign-slots ((flags) hints (:struct x-size-hints))
      (setf flags nil)
      (macrolet
          ((set-field (fld)
             `(setf (foreign-slot-value hints '(:struct x-size-hints) ',fld)
                    (slot-value size-hints ',fld)))
           (encode (flag &rest fields)
             `(when (and ,@(loop for fld in fields collect
                                 `(slot-value size-hints ',fld)))
                (push ,flag flags)
                ,@(loop for fld in fields collect `(set-field ,fld)))))
        (encode :p-position x y)
        (encode :p-size width height)
        (encode :p-min-size min-width min-height)
        (encode :p-max-size max-width max-height)
        (encode :p-resize-inc width-inc height-inc)
        (encode :p-aspect min-aspect-numerator min-aspect-denominator
                max-aspect-numerator max-aspect-denominator)
        (encode :p-base-size base-width base-height)
        (encode :p-win-gravity win-gravity))
      (%set-wm-normal-hints display window hints))))

(defun set-wm-normal-hints-old (display window min-w min-h)
  (with-foreign-object (hints '(:struct x-size-hints))
    (with-foreign-slots
        ((x y width height min-width min-height max-width max-height base-width base-height flags)
         hints (:struct x-size-hints))
      (let ((set-flags (list :p-min-size)))
        (setf min-width min-w
              min-height min-h
              flags set-flags)
        (%set-wm-normal-hints display window hints)))))


(defcfun ("XSetWMProtocols" %set-wm-protocols) :int
  (display-ptr :pointer)
  (win window)
  (atoms (:pointer x-atom))
  (count :int))

(defun set-wm-protocols (display window atoms-list)
  (let ((count (length atoms-list)))
    (with-foreign-object (atoms 'x-atom count)
      (loop for i from 0 below count
            for a in atoms-list
            do (setf (mem-aref atoms 'x-atom i) a))
      (%set-wm-protocols display window atoms count))))

(defun client-message-get-protocol-event (data)
  (with-foreign-slots ((l) data (:union x-client-message-event-data))
    (mem-aref l :long 0)))

(defun client-message-get-timestamp (data)
  (with-foreign-slots ((l) data (:union x-client-message-event-data))
    (mem-aref l :long 1)))

(defcenum (x-wm-initial-state :int)
  (:withdrawn 0)
  (:normal 1)
  (:iconic 3))

(defcstruct x-wm-hints
  (flags :long)
  (input :boolean)
  (initial-state x-wm-initial-state)
  (icon-pixmap pixmap)
  (icon-window window)
  (icon-x :int)
  (icon-y :int)
  (icon-mask pixmap)
  (window-group xid))

(defbitfield x-wm-hints-mask :long
  (:input           #x0001)
  (:initial-state   #x0002)
  (:icon-pixmap     #x0004)
  (:icon-window     #x0008)
  (:icon-position   #x0010)
  (:icon-mask       #x0020)
  (:window-group    #x0040)
  ;; Mind the gap - place of MessageHint (obsolete)
  (:urgency         #x0100))

(defcfun ("XSetWMHints" %set-wm-hints) :int
  (display-ptr :pointer)
  (win window)
  (hints (:pointer (:struct x-wm-hints))))

(defun set-wm-hints (display window &rest attrs)
  (with-foreign-object (hints '(:struct x-wm-hints))
    (let (mask)
      (loop for attr in attrs by #'cddr
            for value in (cdr attrs) by #'cddr do
              (setf mask (nunion mask
                                 (case attr
                                   ((:icon-x :icon-y) (list :icon-position))
                                   (t (list attr)))))
              (let ((k (intern (symbol-name attr) 'barium.xlib)))
                (setf (foreign-slot-value hints '(:struct x-wm-hints) k) value)))
      (setf (foreign-slot-value hints '(:struct x-wm-hints) 'flags)
            (foreign-bitfield-value 'x-wm-hints-mask mask))
      (%set-wm-hints display window hints))))


(defcfun ("XSetTransientForHint" set-transient-for-hint) :int
  (display-ptr :pointer)
  (win window)
  (prop-win window))


;;;; Client to Session Manager Communication
;;;; ---------------------------------------

;;;; Standard Colormaps
;;;; ------------------


;;;; Chapter 15. Resource Manager Functions
;;;; ======================================


;;;; Chapter 16. Application Utility Functions
;;;; =========================================

;;;; Using Latin-1 Keyboard Event Functions
;;;; --------------------------------------

(defcfun ("XRefreshKeyboardMapping" refresh-keyboard-mapping) :int
  (evt (:pointer (:struct x-mapping-event))))

(defconstant +xkb-use-core-kbd+ #x100)
(defconstant +xkb-map-notify-mask+ 2)

(defcfun ("XkbSelectEvents" %xkb-select-events) :boolean
  (display-ptr :pointer)
  (device-spec :uint)
  (bits-to-change :ulong)
  (values-for-bits :ulong))

;; Event type of the XKB extension, or nil if not available
(defvar *xkb-event-base* nil)

;; N.B.: Xlib looks up keys via the XKB keymap if the extension is available.
;; Refreshing that keymap after changes (e.g., via setxkbmap or xmodmap) needs
;; XkbMapNotify events, which have to be selected explicitly; refreshing in
;; response to core MappingNotify events only updates the core keymap.
(defun select-xkb-map-events (dpy)
  (multiple-value-bind (present opcode event-base) (query-extension dpy "XKEYBOARD")
    (declare (ignore opcode))
    (when (and present
               (%xkb-select-events dpy +xkb-use-core-kbd+
                                   +xkb-map-notify-mask+ +xkb-map-notify-mask+))
      (setf *xkb-event-base* event-base))))

(defun refresh-keyboard-mapping-on-xkb-event (evt)
  (when (eql (foreign-slot-value evt '(:union x-event) 'type) *xkb-event-base*)
    (refresh-keyboard-mapping evt)))

(defcfun ("XLookupString" %lookup-string) :int
  (evt (:pointer (:struct x-key-event)))
  (buffer-return :pointer)
  (bytes-buffer :int)
  (keysym-return :pointer)
  (status-in-out :pointer))

(defun locale-encoding ()
  "Return the CFFI encoding of the character set of the current locale, or
nil if it cannot be determined or is not supported."
  #+linux
  (let ((codeset (posix:nl-langinfo posix:CODESET)))
    (if (string= codeset "ANSI_X3.4-1968")
        :ascii
        (let ((encoding (intern (string-upcase codeset) :keyword)))
          (when (ignore-errors (babel-encodings:get-character-encoding encoding))
            encoding))))
  #-linux
  nil)

(defun lookup-string (key-event)
  "Returns the input string corresponding to a keypress."
  (with-foreign-objects ((buffer :char 33) (keysym :unsigned-long))
    (setf (mem-ref keysym :unsigned-long) 0)
    (let ((len (%lookup-string key-event buffer 32 keysym (null-pointer))))
      (setf (mem-aref buffer :char len) 0))
    ;; N.B.: XLookupString returns the string in the encoding of the locale
    (let ((string (or (ignore-errors (foreign-string-to-lisp
                                      buffer :encoding (or (locale-encoding) :utf-8)))
                      (foreign-string-to-lisp buffer :encoding :latin1)))
          (value (mem-ref keysym :unsigned-long)))
      (values (if (zerop (length string)) nil string)
              (or (charcode-keysym value) value)))))

;;;; Determining the Appropriate Visual Type
;;;; ---------------------------------------

(defcfun ("XGetVisualInfo" get-visual-info) :pointer
  (display-ptr :pointer)
  (vinfo-mask :int)
  (vinfo-template :pointer)
  (nitems-returned :pointer))


;;;; Appendix C. Extensions
;;;; ======================

;;;; Basic Protocol Support Routines
;;;; -------------------------------

(defcfun ("XQueryExtension" %query-extension) :boolean
  (display-ptr :pointer)
  (name :string)
  (major-opcode-return (:pointer :int))
  (first-event-return (:pointer :int))
  (first-error-return (:pointer :int)))

(defun query-extension (display name)
  (with-foreign-objects ((opcode :int) (event :int) (error :int))
    (if (%query-extension display name opcode event error)
        (values t (mem-ref opcode :int) (mem-ref event :int) (mem-ref error :int))
        (values nil 0 0 0))))
