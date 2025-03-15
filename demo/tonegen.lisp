;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package :barium-demo)

(defun make-sine-array (buflen i sample-rate amplitude frequency)
  (make-array buflen
              :element-type 'single-float
              :initial-contents
              (loop for j from (* buflen i) below (* buflen (1+ i))
                    collect
                    (coerce ;; satisfy PortAudio expecting single-float
                     (* amplitude (sin (* 2 pi frequency j (/ sample-rate))))
                     'single-float))))

(defun generate-tone (frequency duration)
  "Generate a tone using CL-PortAudio"
  ;; Adapted from source:
  ;; https://goober99.hashnode.dev/learn-common-lisp-by-example-gtk-gui-with-sbcl
  (let ((buflen 1024)
        (sample-rate 44100d0)
        (amplitude 0.5))
    (portaudio:with-audio
      (portaudio:with-default-audio-stream
          (astream 1 1
           :sample-format :float
           :sample-rate sample-rate
           :frames-per-buffer buflen)
        (dotimes (i (round (/ (* duration 1/1000 sample-rate) buflen)))
          (portaudio:write-stream
           astream
           (make-sine-array buflen i sample-rate amplitude frequency)))))))

(defun tonegen ()
  (with-barium ()
    (with-objects
        ((current-freq 440))
        ((win window :title "Tone generator")
         (freq-range range :min 20 :max 20100 :step 1 :page 100 :current 440)
         (freq-slider hslider :parent win :range freq-range :taper :logarithmic)
         (freq-label label :parent win :text "Frequency:" :x-align :right)
         (freq-entry entry :parent win :text "440"
                           :converter #'entry-convert-integer)
         (hz-label label :parent win :text "Hz")
         (tone-label label :parent win :text "♪" :font (make-font :size 28)
                           :x-align :right)
         (tone-combo combobox
                     :parent win :text "A" :editable nil :x-align :center
                     :items '(("C" . 262) ("D" . 294) ("E" . 330) ("F" . 349)
                              ("G" . 392) ("A" . 440) ("B" . 494)))
         (time-label label :parent win :text "Duration:" :x-align :right)
         (time-entry entry :parent win :text "500"
                           :converter #'entry-convert-integer)
         (ms-label label :parent win :text "ms")
         (oct-panel container :parent win)
         (oct-down-btn button :parent oct-panel :figure :arrow-left)
         (oct-label label :parent oct-panel :text "Octave" :x-align :right)
         (oct-up-btn button :parent oct-panel :figure :arrow-right)
         (btn-panel container :parent win)
         (play-btn button :parent btn-panel :text "Play")
         (close-btn button :parent btn-panel :text "Close"))

      (grid-row-configure oct-panel 1 :weight 1 :margin 3)
      (grid-pack oct-panel :rows 1 (oct-down-btn :margin-right 6)
                 oct-label (oct-up-btn :margin-left 6))
      (grid-col-configure oct-panel 1 :min-size 32)
      (grid-col-configure oct-panel 3 :min-size 32)

      (grid-pack btn-panel :rows 1 play-btn close-btn)
      (grid-col-configure-all btn-panel :weight 1)

      (grid-col-configure win 1 :margin-left 10)
      (grid-col-configure win 2 :weight 1)
      (grid-col-configure win 4 :weight 0.4)
      (grid-col-configure win 7 :margin-right 10)
      (grid-row-configure win 1 :margin 5)
      (grid-row-configure win 4 :margin 5)
      (grid-pack win :columns 7
                 (freq-slider :colspan 7)
                 freq-label (freq-entry :margin 3) hz-label :skip
                 tone-label (tone-combo :colspan 2 :margin 3)
                 time-label (time-entry :margin 3) ms-label :skip
                 (oct-panel :colspan 3)
                 (btn-panel :colspan 7))

      (labels
          ((set-freq (freq)
             (unless (= current-freq freq)
               (setf current-freq freq)
               (set-range-current freq-range freq)
               (set-text freq-entry (format nil "~d" freq))
               (set-text tone-combo
                         (or (car (find freq (get-items tone-combo)
                                        :test #'= :key #'cdr))
                             "")))))

        (with-signal freq-range :value-changed
          (set-freq (range-current freq-range)))

        (with-signal freq-entry :value-entered
          (set-freq (get-value freq-entry)))

        (with-signal tone-combo :selection-changed
          (set-freq (cdr (get-selected-item tone-combo))))

        (with-signal oct-down-btn :clicked
          (set-freq (max 20 (round (/ current-freq 2)))))

        (with-signal oct-up-btn :clicked
          (set-freq (min (* current-freq 2) 20000))))

      (with-signal play-btn :clicked
        (generate-tone current-freq (get-value time-entry)))

      (with-signal close-btn :clicked
        (close-window win))

      (show win)
      (event-loop))))
