(in-package #:barium)

(defun grid-attach (widget row col
                    &key (sticky "") (rowspan 1) (colspan 1)
                      pad pad-x pad-y pad-left pad-right pad-top pad-bottom
                      margin margin-x margin-y
                      margin-left margin-right margin-top margin-bottom)
  'nyi)

(defun grid-detach (widget)
  'nyi)

(defun grid-configure (widget
                       &key sticky rowspan colspan
                         pad pad-x pad-y pad-left pad-right pad-top pad-bottom
                         margin margin-x margin-y
                         margin-left margin-right margin-top margin-bottom)
  'nyi)

(defun grid-row-configure (widget row
                           &key weight min-size pad pad-top pad-bottom)
  'nyi)

(defun grid-col-configure (widget col
                           &key weight min-size pad pad-left pad-right)
  'nyi)
