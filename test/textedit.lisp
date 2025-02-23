;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-test)

(defvar *words*
  (list
   "advantage" "aggregate" "architecture" "assessment" "asset" "ball park"
   "bandwidth" "benchmark" "best in class" "best practice" "braindump" "brand"
   "business opportunity" "call to action" "center of excellence" "challenges"
   "communication" "compelling" "conversation" "core competency" "cost"
   "critical path" "customer service" "data mining" "deep dive" "deliverable"
   "diversity" "drop the ball" "dynamic" "ETA" "emerging" "ecosystem" "engage"
   "execute" "experience" "fault tolerant" "flagship" "game plan" "go to market"
   "growth" "hardball" "high-level" "in a nutshell" "innovative" "integration"
   "leadership" "level playing field" "leverage" "market leader" "metadata"
   "metrics" "milestone" "mindset" "networking" "niche" "objectives"
   "on the same page" "open source" "outcome" "outsource" "paradigm"
   "perspective" "proactive" "promotion" "prototype" "ROI" "reactivation"
   "run it up the flagpole" "scope" "seamless" "segment" "service oriented"
   "strategy" "streamline" "sustainable" "tailwinds" "team" "transformation"
   "vice president" "vision" "workflow" "wow factor"))

(defun random-word ()
  (nth (random (length *words*)) *words*))

(define-barium-test test-textedit ()
  (with-objects ()
      ((win window :width 600 :height 430 :title "textedit | Barium test")
       (button-bar container :parent win)
       (lxa label :parent button-bar :text "x-align" :x-align :right :padding 5)
       (bxl button :parent button-bar :text ":left")
       (bxc button :parent button-bar :text ":center")
       (bxr button :parent button-bar :text ":right")

       (lya label :parent button-bar :text "y-align" :x-align :right :padding 5)
       (byt button :parent button-bar :text ":top")
       (bym button :parent button-bar :text ":middle")
       (byb button :parent button-bar :text ":bottom")

       (lwr label :parent button-bar :text "wrap" :x-align :right :padding 5)
       (bwn button :parent button-bar :text ":none")
       (bww button :parent button-bar :text ":word")
       (bwc button :parent button-bar :text ":char")

       (lpd label :parent button-bar :text "padding" :x-align :right :padding 5)
       (bp0 button :parent button-bar :text "0")
       (bp5 button :parent button-bar :text "5")
       (bp20 button :parent button-bar :text "20")

       (te textedit :parent win :background #xddffff
                    :font (make-font :family "Arial" :size 24))

       (button button :parent win :x 0 :y 400 :text "Blah!")
       (close button :parent win :x 200 :y 400 :text "Close"))

    (flet
        ((update ()
           (loop repeat (+ 3 (random 6)) do
             (progn
               (if (= 0 (random 10))
                   (set-text te (format nil "~A~%~A" (get-text te) (random-word)))
                   (set-text te (format nil "~A ~A" (get-text te) (random-word))))))))

      (with-signal button :clicked
        (update)))

    (grid-col-configure button-bar 1 :weight 1)
    (grid-col-configure button-bar 5 :weight 1)
    (grid-pack button-bar :columns 8
               lxa bxl bxc bxr   lwr bwn bww bwc
               lya byt bym byb   lpd bp0 bp5 bp20)
    (grid-pack win :columns 2
               (button-bar :colspan 2)
               (te :colspan 2)
               button close)
    (grid-col-configure win 1 :weight 1 :min-size 100)
    (grid-col-configure win 2 :weight 1 :min-size 100)
    (grid-row-configure win 1 :weight 0 :min-size 30)
    (grid-row-configure win 2 :weight 1 :min-size 100)
    (grid-row-configure win 3 :weight 0 :min-size 30)

    (show win)

    (with-signal bxl :clicked (set-x-align te :left))
    (with-signal bxc :clicked (set-x-align te :center))
    (with-signal bxr :clicked (set-x-align te :right))

    (with-signal byt :clicked (set-y-align te :top))
    (with-signal bym :clicked (set-y-align te :middle))
    (with-signal byb :clicked (set-y-align te :bottom))

    (with-signal bwn :clicked (set-wrap te :none))
    (with-signal bww :clicked (set-wrap te :word))
    (with-signal bwc :clicked (set-wrap te :char))

    (with-signal bp0 :clicked (set-padding te 0))
    (with-signal bp5 :clicked (set-padding te 5))
    (with-signal bp20 :clicked (set-padding te 20))

    (with-signal close :clicked
      (close-window win))))
