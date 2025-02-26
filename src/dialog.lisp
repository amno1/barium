;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defun popup-choice-dialog (parent fg-color bg-color text &rest choices)
  "Pop up a dialog on parent with the given colors and text. Present the user
with clickable choices (buttons) below the text. Each choice is a pair of &rest
arguments: a string to put on the button and a lambda to invoke in case the user
clicked on that choice. These lambdas should contain whatever continuation is
appropriate for each choice. The easy way is to emit signals on a main widget
to be bound to in other parts of the program."
  (with-objects
      ((qp (xlib:query-pointer (context-dpy *context*) (widget-xwin parent))))
      ((popup window :popup-for parent :x (getf qp :win-x) :y (getf qp :win-y)
                     :border-width 5 :border-color bg-color)
       (label label :parent popup :text text :x-align :center :padding 10
                    :background bg-color :color fg-color))

    (with-event (popup button-press-event (button x y))
      (declare (ignore button x y))
      (setf qp (xlib:query-pointer (context-dpy *context*) (widget-xwin parent)))
      (set-x popup (getf qp :root-x))
      (set-y popup (getf qp :root-y))
      (set-geometry popup))

    (grid-attach label 1 1 :colspan (/ (length choices) 2))
    (loop for btxt in choices by #'cddr
          for bfn in (cdr choices) by #'cddr
          for col = 1 then (1+ col) do
            (let ((btn (make-instance 'button :parent popup :text btxt))
                  (fn bfn))
              (bind btn :clicked
                    #'(lambda (w)
                        (declare (ignore w))
                        (close-window popup)
                        (when fn
                          (funcall fn))))
              (grid-attach btn 2 col)
              (grid-col-configure popup col :weight 1)))

    (show popup)))

(defun popup-validation-failure (client text)
  "Pop up an error text under the given client widget. The popup will disappear
on the next mouse click or keypress, and the client widget will receive focus."
  (with-objects
      ((parent (widget-parent client)))
      ((popup window :popup-for parent
                     :x (widget-x client)
                     :y (+ (widget-y client) (widget-height client))
                     :base-width (widget-width client) :height 30
                     :border-width 5 :border-color #xff0000
                     :background #xff0000)
       (label label :parent popup :text text :x-align :center :padding 5
                    :background #xff0000 :color #xffffff))

    (grid-attach label 1 1)

    (with-event (popup button-press-event ())
      (close-window popup)
      (focus client))

    (with-event (popup key-press-event ())
      (close-window popup)
      (focus client))

    (show popup)))
