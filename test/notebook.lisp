;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(defvar *nb-tab-imgs* (list "xc150" "xc20" "xc52" "xc62"))

(define-barium-test test-notebook ()
  (labels
      ((word ()
         (string-capitalize (random-word)))
       (blurb ()
         (base:strjoin (loop for i from 0 to (1+ (random 35))
                             collect (random-word))
                       " "))
       (next-img ()
         (let ((name (car *nb-tab-imgs*)))
           (setf *nb-tab-imgs*
                 (append (cdr *nb-tab-imgs*) (list (car *nb-tab-imgs*))))
           (make-instance 'image :source (test-image-path name))))
       (make-page (nb)
         (with-objects ()
             ((panel container :parent nb)
              (sb scrollbox :parent panel :hscroll :auto :vscroll :auto)
              (tv textview :parent sb :text (blurb)
                           :color (rgb-adjust-lumi (random-color) 0.5)
                           :x-align :center :y-align :middle)
              (subpanel container :parent panel)
              (ins-pre-btn button :parent subpanel :text "Insert page before")
              (ins-post-btn button :parent subpanel :text "Insert page after")
              (add-ctab-btn button :parent subpanel :text "Icon tab!")
              (del-this-btn button :parent subpanel :text "Remove this"))
           (grid-col-configure panel 1 :weight 1)
           (grid-row-configure panel 1 :weight 1)
           (grid-pack panel :columns 1 sb subpanel)
           (grid-row-configure subpanel 1 :margin 6)
           (grid-pack subpanel :rows 1 ins-pre-btn ins-post-btn add-ctab-btn
                      del-this-btn)
           (with-signal ins-pre-btn :clicked
             (insert-page nb (make-page nb) (word) (selected-page nb)))
           (with-signal ins-post-btn :clicked
             (insert-page nb (make-page nb) (word) (1+ (selected-page nb))))
           (with-signal add-ctab-btn :clicked
             (append-page nb (make-page nb)
                          (make-notebook-tab-with-image nb (next-img) (word))))
           (with-signal del-this-btn :clicked
             (when (< 0 (get-page-count nb))
               (delete-page nb (selected-page nb))))
           panel)))
    (with-objects ()
        ((win window :title "notebook | Barium test")
         (panel container :parent win)
         (append-btn button :parent panel :text "Append page")
         (select-next-btn button :parent panel :text "Select next")
         (del-1st-btn button :parent panel :text "Remove first")
         (del-last-btn button :parent panel :text "Remove last")
         (del-selected-btn button :parent panel :text "Remove selected")
         (nb notebook :parent win))

      (append-page nb (make-page nb) "abrakadabra!")
      (append-page nb (make-page nb) (word))

      (grid-col-configure win 1 :weight 1 :min-size 600)
      (grid-row-configure win 2 :weight 1 :min-size 400)
      (grid-pack win :columns 1 panel (nb :margin 6))
      (grid-row-configure panel 1 :margin 6)
      (grid-pack panel :rows 1 append-btn select-next-btn
                 del-1st-btn del-last-btn del-selected-btn)

      (with-signal nb :page-changed
        (format t "~&Selected page: ~A~%" (selected-page nb)))

      (with-signal append-btn :clicked
        (append-page nb (make-page nb) (word)))

      (with-signal select-next-btn :clicked
        (when (< 0 (get-page-count nb))
          (set-selected-page nb (mod (1+ (selected-page nb))
                                     (get-page-count nb)))))

      (with-signal del-1st-btn :clicked
        (when (< 0 (get-page-count nb))
          (delete-page nb 0)))

      (with-signal del-last-btn :clicked
        (when (< 0 (get-page-count nb))
          (delete-page nb (1- (get-page-count nb)))))

      (with-signal del-selected-btn :clicked
        (when (< 0 (get-page-count nb))
          (delete-page nb (selected-page nb))))

      (show win))))
