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
  (let* ((top-win (make-instance 'top-window :width 600 :height 430
                                             :title "Barium test"))
         (button-bar (make-instance 'container :parent top-win))
         (lxa (make-instance 'label :parent button-bar :text "x-align"
                                    :x-align :right :padding 5))
         (bxl (make-instance 'button :parent button-bar :text ":left"))
         (bxc (make-instance 'button :parent button-bar :text ":center"))
         (bxr (make-instance 'button :parent button-bar :text ":right"))

         (lya (make-instance 'label :parent button-bar :text "y-align"
                                    :x-align :right :padding 5))
         (byt (make-instance 'button :parent button-bar :text ":top"))
         (bym (make-instance 'button :parent button-bar :text ":middle"))
         (byb (make-instance 'button :parent button-bar :text ":bottom"))

         (lwr (make-instance 'label :parent button-bar :text "wrap"
                                    :x-align :right :padding 5))
         (bwn (make-instance 'button :parent button-bar :text ":none"))
         (bww (make-instance 'button :parent button-bar :text ":word"))
         (bwc (make-instance 'button :parent button-bar :text ":char"))

         (lpd (make-instance 'label :parent button-bar :text "padding"
                                    :x-align :right :padding 5))
         (bp0 (make-instance 'button :parent button-bar :text "0"))
         (bp5 (make-instance 'button :parent button-bar :text "5"))
         (bp20 (make-instance 'button :parent button-bar :text "20"))

         (te (make-instance 'textedit
                            :parent top-win :background #xddffff
                            :font (make-font :family "Arial" :size 24)))

         (button (make-instance 'button :parent top-win :x 0 :y 400
                                        :text "Blah!"))
         (close (make-instance 'button :parent top-win :x 200 :y 400
                                       :text "Close")))

    (flet
        ((update ()
           (loop repeat (+ 3 (random 6)) do
             (progn
               (if (= 0 (random 10))
                   (set-text te (format nil "~A~%~A" (get-text te) (random-word)))
                   (set-text te (format nil "~A ~A" (get-text te) (random-word))))))))

      (with-signal button :clicked
        (update)))

    (grid-col-configure button-bar 0 :weight 1)
    (grid-col-configure button-bar 4 :weight 1)

    (grid-attach lxa 0 0)
    (grid-attach bxl 0 1)
    (grid-attach bxc 0 2)
    (grid-attach bxr 0 3)

    (grid-attach lya 1 0)
    (grid-attach byt 1 1)
    (grid-attach bym 1 2)
    (grid-attach byb 1 3)

    (grid-attach lwr 0 4)
    (grid-attach bwn 0 5)
    (grid-attach bww 0 6)
    (grid-attach bwc 0 7)

    (grid-attach lpd 1 4)
    (grid-attach bp0 1 5)
    (grid-attach bp5 1 6)
    (grid-attach bp20 1 7)

    (grid-attach button-bar 0 0 :colspan 2)
    (grid-attach te 1 0 :colspan 2)
    (grid-attach button 2 0)
    (grid-attach close 2 1)

    (grid-col-configure top-win 0 :weight 1 :min-size 100)
    (grid-col-configure top-win 1 :weight 1 :min-size 100)
    (grid-row-configure top-win 0 :weight 0 :min-size 30)
    (grid-row-configure top-win 1 :weight 1 :min-size 100)
    (grid-row-configure top-win 2 :weight 0 :min-size 30)

    (show top-win)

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
      (close-window top-win))))
