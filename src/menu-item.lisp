;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defclass menu-item (label pointer-focus-receiver active-settable)
  ;; Configuration
  ((menu :initarg :menu :initform nil :documentation
         "Cascading submenu opened by this item, or nil. Can be a function
with no arguments that returns the menu, evaluated on demand.")
   (fn :initarg :lambda :initform nil :documentation
       "Function (with no arguments) to evaluate when this item is selected")
   (sig :initarg :signal :initform nil :documentation
        "Signal to emit on the toplevel window when this item is selected")
   (icon :initarg :icon :initform nil :documentation
         "Icon to display in front of this item, or nil")
   (hotkey :initarg :hotkey :initform nil :documentation
           "Hotkey for this item, or nil")
   (tick-fn :initarg :tick-fn :initform nil
            :documentation
            "Closure to evaluate when building the menu, or nil.
If `tick-fn' is non-null, this item will have a tick box; if `tick-fn'
evaluates to t, the box will be ticked. The closure is evaluated each
time the menu is opened.")
   (radio-fn :initarg :radio-fn :initform nil
             :documentation
             "Closure to evaluate when building the menu, or nil.
If `radio-fn' is non-null and evaluates to the value of `radio-value',
this item will have a radio selector displayed. The closure is
evaluated each time the menu is opened.")
   (radio-value :initarg :radio-value :initform nil
                :documentation
                "For radio items (non-null `radio-fn'), this slot
holds the value `radio-fn' must return for the item to be selected.")
   (active-fn :initarg :active-fn :initform nil
              :documentation
              "Closure to evaluate when building the menu, or nil.
If active-fn is non-null, this item will be active according to the
result of evaluating it.")

   ;;; State
   ;; Index of this item in the list of items
   (idx :initarg :idx :initform nil)
   ;; Accelerator key, if any, or nil
   (accel-key :initform nil)
   ;; Position of accelerator key in text, or nil
   (accel-pos :initform nil)
   ;; boolean showing whether item is currently active (selected)
   (selected :initform nil)
   ;; Currently open sub-menu for this item, or nil
   (opened :initform nil)
   ;; Deferred action to open or close cascading submenu
   (deferred-open :initform nil)))

(defmethod print-slots :after ((i menu-item) stream)
  (with-slots (menu fn sig icon hotkey tick-fn) i
    (format stream " MENU=~A FN=~A SIG=~A ICON=~A HOTKEY=~A TICK-FN=~A"
            menu fn sig icon hotkey tick-fn)))

(defun make-menu-item (parent args)
  (apply #'make-instance 'menu-item :parent parent args))

(defmethod initialize-instance :around
    ((i menu-item)
     &rest args
     &key parent (background :inherit)
       (font (get-prop-value :ui.menu.font))
       (text "menu-item") (padding 3) event-flags)

  (let ((evf (union event-flags '(:button-press-mask
                                  :button-release-mask))))

    (setf (getf args :font) font
          (getf args :text) text
          (getf args :padding) padding
          (getf args :x-align) :left
          (getf args :y-align) :middle
          (getf args :background) (resolve-background background parent)
          (getf args :event-flags) evf)
    (apply #'call-next-method i args)))

(defmethod initialize-instance :after
    ((m menu-item)
     &key)

  (with-slots (text accel-key accel-pos) m
    (setf accel-pos (position #\& text)
          text (remove #\& text :count 1))
    (when accel-pos
      (setf accel-key (char-downcase (char text accel-pos)))))

  (with-slots (active-fn) m
    (when active-fn
      (set-active m (funcall active-fn))))

  (update-base-size m))

(defmethod update-base-size ((m menu-item))
  (with-slots (font text padding menu hotkey) m
    (with-cairo (cr m)
      (select-font cr font)
      (let* ((is (get-prop-value :ui.menu.icon.size))
             (text-width (line-width cr text))
             (hotkey-txt (keyspec-to-str hotkey))
             (hotkey-width (if hotkey
                               (+ (* 2 padding) (line-width cr hotkey-txt))
                               0))
             (fex (cairo:font-extents cr))
             (row-height (cairo:font-extents-height fex))
             (arrow-width (if menu row-height 0))
             (extra-right-pad 12)
             (base-width (+ is extra-right-pad (* 2 padding) text-width
                            (max hotkey-width arrow-width)))
             (base-height (max (+ (* 2 padding) row-height)
                               (+ is (* 2 1.5)))))
        (set-base-size m base-width base-height))))
  (redraw m))

(defmethod set-selected ((i menu-item) value)
  (with-slots (selected) i
    (setf selected value))
  (redraw i))

(defmethod draw ((i menu-item))
  (with-slots (font text padding width height menu icon hotkey
               tick-fn radio-fn radio-value selected accel-pos) i
    (let* ((area-color (if selected
                           (get-prop-value :ui.menu.bg-selected)
                           (widget-background i)))
           (is (get-prop-value :ui.menu.icon.size))
           (tick-size (- is 4)))
      (with-cairo (cr i)
        ;; Clear background
        (set-source-rgb cr area-color)
        (cairo:paint cr)
        ;; Render text
        (select-font cr font)
        (let* ((fex (cairo:font-extents cr))
               (rh (cairo:font-extents-height fex))
               (tex (cached-text-extents cr text))
               (text-x (+ is padding))
               (text-y (text-y height fex tex :middle padding)))
          (cairo:move-to cr text-x text-y)
          (set-source-rgb cr (get-color i))
          (cairo:show-text cr text)
          (when accel-pos
            ;; Render accelerator mark
            (let* ((dx1 (line-width cr (subseq text 0 accel-pos)))
                   (dx2 (line-width cr (subseq text 0 (1+ accel-pos))))
                   (ty (+ text-y 2)))
              (set-source-rgb cr (get-prop-value :ui.accelerator.color))
              (cairo:set-line-width cr 1.5)
              (cairo:move-to cr (+ text-x dx1) ty)
              (cairo:line-to cr (+ text-x dx2) ty)
              (cairo:stroke-path cr)))
          ;; Render right-arrow for cascading submenu, or hotkey
          (cond
            (menu
             (let ((ay (/ (- height rh) 2)))
               (draw-figure cr (- width rh) ay rh rh #x000000 :arrow-right)))
            (hotkey
             (let* ((hotkey-txt (keyspec-to-str hotkey))
                    (tw (line-width cr hotkey-txt)))
               (cairo:move-to cr (- width (* 2 padding) tw) text-y)
               (set-source-rgb cr (get-prop-value :ui.menu.hotkey.color))
               (cairo:show-text cr hotkey-txt))))
          ;; Render icon, tick-box or radio selector
          (cond
            (icon
             (let ((iw (get-width icon))
                   (ih (get-height icon)))
               (cairo:scale cr (/ is iw) (/ is ih))
               (cairo:set-source-surface cr (get-surface icon)
                                         (* 1 (/ iw is)) (* 2 (/ ih is))))
             (cairo:paint cr))
            (tick-fn
             (let ((fig (if (funcall tick-fn) :box-ticked :box-unticked)))
               (draw-figure cr 2.5 2.5 tick-size tick-size #x000000 fig)))
            (radio-fn
             (let ((fig (if (equal (funcall radio-fn) radio-value)
                            :radio-selected
                            :radio-unselected)))
               (draw-figure cr 2.5 2.5 tick-size tick-size #x000000 fig)))))))))

(defmethod focus-changed-hook ((i menu-item))
  (with-slots (menu has-pointer-focus opened idx parent deferred-open) i
    (when deferred-open
      (remove-event-source deferred-open)
      (setf deferred-open nil))
    (when has-pointer-focus
      (setf (menu-sel-idx parent) idx)
      (cond
        ((and (not (null (menu-opened parent)))
              (not (eq i (menu-opened parent))))
         (setf deferred-open
               (base:make-deferred-lambda (1/5)
                 (when (and (not (null (menu-opened parent)))
                            (not (eq i (menu-opened parent))))
                   (collapse-down (menu-opened parent))
                   (when menu
                     (setf opened (popup i menu :right)
                           (menu-opened parent) i)))))
         (add-event-source deferred-open))
        ((and menu (null (menu-opened parent)))
         (setf deferred-open
               (base:make-deferred-lambda (1/3)
                 (when (null (menu-opened parent))
                   (setf opened (popup i menu :right)
                         (menu-opened parent) i))))
         (add-event-source deferred-open)))))
  (redraw i))

(defmethod activate ((i menu-item))
  (with-slots (menu fn sig opened idx parent) i
    (if menu
        (setf opened (popup i menu :right)
              (menu-opened parent) i)
        (progn
          (collapse-up i)
          ;; N.B.: invoke handler asynchronously so the menu will
          ;; already be closed and X input grab released, should the
          ;; handler crash...
          (add-event-source
           (base:make-deferred-lambda (1/20)
             (when fn
               (funcall fn))
             (when sig
               (emit (get-toplevel-window i) sig))))))))

(defmethod on-event :before ((i menu-item) (e destroy-notify-event))
  (with-slots (deferred-open) i
    (when deferred-open
      (remove-event-source deferred-open))))

(defmethod on-event ((i menu-item) (e button-press-event))
  (with-slots (button) e
    (when (= 1 button)
      (activate i))))

(defmethod collapse-up ((i menu-item))
  (with-slots (parent opened) i
    (collapse-up parent)
    (setf opened nil))
  (redraw i))

(defmethod collapse-down ((i menu-item))
  (with-slots (opened parent) i
    (when opened
      (collapse-down opened)
      (setf opened nil
            (menu-opened parent) nil)))
  (redraw i))
