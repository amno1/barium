;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(define-barium-test test-fonts ()
  (with-objects
      ((fontsize 20)
       (dpy (ba::context-dpy ba::*context*))
       (screen (ba::context-screen ba::*context*))
       (fnames (xft:list-font-names dpy screen))
       font-labels)
      ((win window :title "fonts | Barium test")
       (panel container :parent win)
       (caption label :parent panel
                      :text (format nil "~d fonts found." (length fnames)))
       (size-label label :parent panel :text "Size:")
       (size-entry entry :parent panel :chars 2 :text (format nil "~d" fontsize)
                         :converter #'entry-convert-integer)
       (close button :parent panel :text "Close")
       (sbox scrollbox :parent win :hscroll :auto :vscroll :auto)
       (outer-table container :parent sbox)
       (table container :parent outer-table))

    (grid-pack panel :rows 1 caption (size-label :margin-left 10)
               size-entry (close :margin-left 10))
    (grid-col-configure panel 1 :weight 1)
    (grid-pack win :columns 1 sbox (panel :margin 5))
    (grid-col-configure win 1 :weight 1)
    (grid-row-configure win 1 :weight 1 :min-size 400)

    ;; N.B.: for performance reasons, there are two containers, embedded.
    ;; The scrollable `outer-table' has only a single widget in it: the
    ;; inner `table'. In theory, this is not strictly necessary; the table
    ;; containing all labels could be scrolled directly.
    ;; In practice, sending potentially hundreds of geometry (move/resize)
    ;; requests to X on each move of a scrollbar is asking for trouble...
    (grid-pack outer-table :columns 1 table)

    (loop for font in fnames
          for n = 1 then (1+ n)
          do (with-objects
                 ((bg (if (= (mod n 2) 0) #xe5e5e5 #xffffff)))
                 ((lnr label :parent table :text (format nil "~d." n) :padding 2
                             :background bg :x-align :right)
                  (lname label :parent table :text font :background bg)
                  (lface label :parent table :background bg :padding 2 :text font
                               :font (make-font :family font :size fontsize)))
               (grid-attach lnr n 1)
               (grid-attach lname n 2)
               (grid-attach lface n 3)
               (push lface font-labels)))
    (setf font-labels (nreverse font-labels))

    (with-signal size-entry :value-entered
      (unless (= fontsize (get-value size-entry))
        (setf fontsize (get-value size-entry))
        (loop for f in fnames
              for l in font-labels do
          (set-font l (make-font :family f :size fontsize)))))

    (with-signal close :clicked
      (close-window win))

    (show win)))
