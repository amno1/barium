;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(defun menu-items ()
  '(("Window" . test-window-body)
    ("Transient & pop-up" . test-transient-and-popup-window-body)
    ("Multiple windows" . test-multiple-windows-body)
    ("Grid" . test-grid-body)
    ("Grid 2" . test-grid-2-body)
    ("Grid 3" . test-grid-3-body)
    ("Pane" . test-pane-body)
    ("Menu" . test-menubar-and-popup-body)
    ("Container" . test-container-body)
    ("Cairo" . test-cairo-body)
    ("Image" . test-cairo-image-body)
    ("Combobox" . test-combobox-body)
    ("Fonts" . test-fonts-body)
    ("Chessboard" . test-chessboard-body)
    ("Textview" . test-textview-body)
    ("Textedit" . test-textedit-body)
    ("Range" . test-range-body)
    ("Slider" . test-slider-body)
    ("Slider 2" . test-slider-2-body)
    ("Scrollbox" . test-scrollbox-body)
    ("Listbox" . test-listbox-body)
    ("Listbox 2" . test-listbox-2-body)
    ("Notebook" . test-notebook-body)
    ("Dialog" . test-dialog-body)
    ("Event loop" . test-event-loop-body)
    ("Shell" . test-shell-body)
    ("GL area" . test-gl-body)
    ("GL two areas" . test-gl-2-body)
    ("GL array" . test-gl-array-body)
    ("GL gears" . test-gl-gears-body)
    ("GL shader-vao" . test-gl-shader-vao-body)
    ("Inspector" . test-inspector-body)))

(defun test-menu ()
  #+sbcl
  (progn
    (sb-profile:unprofile)
    (sb-profile:profile
     cairo:paint cairo:stroke-path cairo:fill-path cairo:rectangle
     cairo:select-font-face cairo:text-extents-slow cairo:show-text
     cairo:image-surface-create cairo:image-surface-create-from-png
     ba::process-events bind unbind emit ba::on-event
     ba::layout ba::draw ba::get-widget ba::set-size ba::set-position
     ba::set-geometry gl-make-current gl-swap-buffers))

  (with-barium ()
    (with-objects
        ((cols 3)
         (menu (menu-items)))
        ((win window :title "test-menu | Barium test")
         (close button :parent win :text "Close"
                       :focus-id (1+ (length menu))))
      (loop
        for (title . fun) in menu
        for n = 0 then (1+ n) do
          (let ((button (make-instance 'button :parent win :text title))
                (f fun))
            (grid-attach button (truncate (/ n cols)) (mod n cols))
            (with-signal button :clicked
              (funcall f))))

      (grid-attach close (truncate (/ (length menu) cols))
                   (mod (length menu) cols))
      (grid-col-configure-all win :weight 1)
      (grid-row-configure-all win :weight 1)
      (with-signal close :clicked
        (close-window win))

      (show win)
      (event-loop)))

  #+sbcl
  (progn
    (sb-profile:report)
    (sb-profile:reset)))
