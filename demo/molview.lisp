;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

;;;; This demo is an example derived from Doug Hoyte's Molecule Viewer
;;;; distributed as an example program of cl-opengl (examples/misc):
;;;;     https://github.com/3b/cl-opengl/blob/master/examples/misc/molview.lisp
;;;; The below notice has been preserved verbatim from the original:

;; Doug Hoyte, March 2007
;; Assignment 2: Molecule Viewer
;; COSC414 with Dr. Alan Paeth, UBC Okanagan

(in-package :barium-demo)

(defvar *help-text*
  "x/X - Rotate molecule around X axis
y/Y - Rotate molecule around Y axis
z/Z - Rotate molecule around Z axis
t/T - Rotate light source around ϑ
p/P - Rotate light source around φ
r/R - Increase/decrease red light component
g/G - Increase/decrease green light component
b/B - Increase/decrease blue light component
s/S - Increase/decrease number of sphere slices
m   - Toggle solid vs wire-frame sphere
l   - Toggle showing light source
w   - Toggle \"random walk\" testing mode
?   - Show key bindings (this window)

q or Escape - Quit program")

(defun create-help-window (main-win)
  (with-objects ()
      ((win window :transient-for main-win
                   :title "Key bindings | Molecule Viewer")
       (hdr label :parent win :background #xffffe0
                  :text "Key bindings" :x-align :center :padding 20
                  :font (make-font :size 28 :weight :bold))
       (tv textview :parent win :background #xffffe0 :padding 20
                    :font (make-font :family "Liberation Mono" :size 20)
                    :text *help-text* :wrap :none :x-align :left :y-align :top)
       (close button :parent win :text "Dismiss"))

    (grid-col-configure win 1 :weight 1)
    (grid-row-configure win 2 :weight 1)
    (grid-pack win :columns 1 hdr tv close)

    (with-registered-key win '(:escape) key
      (close-window win))
    (with-signal close :clicked
      (close-window win))

    (with-event (win close-event ())
      (emit main-win :help-window-closed))

    (show win)
    win))

(alexandria:define-constant water
  '((O  0.000 0.000 0.000)
    (H -0.900 0.000 0.000)
    (H  0.000 1.000 0.000))
  :test 'equal)

(alexandria:define-constant ethanol
  '((C -0.426  -0.115  -0.147)
    (O -0.599   1.244  -0.481)
    (H -0.750  -0.738  -0.981)
    (H -1.022  -0.351   0.735)
    (H -1.642   1.434  -0.689)
    (C  1.047  -0.383   0.147)
    (H  1.370   0.240   0.981)
    (H  1.642  -0.147  -0.735)
    (H  1.180  -1.434   0.405))
  :test 'equal)

;; Variables/Constants
(defconstant *rot-step* 5)
(defvar *light-dist* 5)
(defconstant *light-rot-step* .0872664625) ; 5 degrees in radians
(defconstant *colour-step* .1)

(defun random-interval (bot top)
  (+ (* (- top bot) (/ (random 100000) 100000.0)) bot))

(defun molview ()
  (with-barium ()
    (with-objects
        ((slices 40)
         (view-rotx-vel 0)
         (view-roty-vel 0)
         (view-rotz-vel 0)
         (last-update 0)
         (counter 0)
         origclick
         origrot
         help-window)
        ((win window :title "Doug Hoyte's Molecule Viewer with Barium")
         (gl-area gl-area :parent win :event-flags '(:button-press-mask
                                                     :button1-motion-mask))
         (status label :parent win :background #x000000 :color #x909090
                       :font (make-font :family "DejaVu Sans Mono" :size 15))

         (pmol container :parent win)
         (lmol label :parent pmol :text "Model"
                     :border-width 1 :border-color #x888888
                     :x-align :center :font (make-font :weight :bold))
         (cmol combobox :parent pmol :text "ethanol" :editable nil
                        :items `(("ethanol" . ,ethanol) ("water" . ,water)))
         (cbwire checkbutton :parent pmol :text "Wire-frame")
         (lslices label :parent pmol :text "Slices:")
         (eslices entry :parent pmol :converter #'entry-convert-integer)

         (prot container :parent win)
         (lrot label :parent prot :text "Rotation"
                     :border-width 1 :border-color #x888888
                     :x-align :center :font (make-font :weight :bold))
         (lx label :parent prot :text "x:")
         (rx range :min 0 :max 370 :step 1 :page 10 :current 180)
         (sx hslider :parent prot :range rx)
         (ly label :parent prot :text "y:")
         (ry range :min 0 :max 370 :step 1 :page 10 :current 180)
         (sy hslider :parent prot :range ry)
         (lz label :parent prot :text "z:")
         (rz range :min 0 :max 370 :step 1 :page 10 :current 180)
         (sz hslider :parent prot :range rz)

         (plsrc container :parent win)
         (llsrc label :parent plsrc :text "Light source"
                      :border-width 1 :border-color #x888888
                      :x-align :center :font (make-font :weight :bold))
         (cblsrc checkbutton :parent plsrc :text "Show")
         (ltheta label :parent plsrc :text "ϑ:" :x-align :right)
         (rtheta range :min 0 :max (* 2 pi) :step 0.01 :page 0 :current 0)
         (stheta hslider :parent plsrc :range rtheta)
         (lphi label :parent plsrc :text "φ:" :x-align :right)
         (rphi range :min 0 :max (* 2 pi) :step 0.01 :page 0 :current 0)
         (sphi hslider :parent plsrc :range rphi)
         (lred label :parent plsrc :text "red:" :x-align :right)
         (rred range :min 0 :max 1.1 :step 0.01 :page 0.1 :current 0.8)
         (sred hslider :parent plsrc :range rred)
         (lgreen label :parent plsrc :text "green:" :x-align :right)
         (rgreen range :min 0 :max 1.1 :step 0.01 :page 0.1 :current 0.8)
         (sgreen hslider :parent plsrc :range rgreen)
         (lblue label :parent plsrc :text "blue:" :x-align :right)
         (rblue range :min 0 :max 1.1 :step 0.01 :page 0.1 :current 0.8)
         (sblue hslider :parent plsrc :range rblue)

         (pbottom container :parent win)
         (cbwalk checkbutton :parent pbottom :text "Random walk")
         (lsite label :parent pbottom :text "tomscii.sig7.se/barium"
                      :color #x606060 :x-align :center)
         (keys button :parent pbottom :text " ? ")
         (close button :parent pbottom :text "Close"))

      (grid-col-configure pmol 1 :margin 6)
      (grid-col-configure pmol 2 :weight 1 :margin 6)
      (grid-pack pmol :columns 2 (lmol :colspan 2 :margin-y 10)
                 (cmol :colspan 2) (cbwire :colspan 2)
                 lslices eslices)

      (grid-col-configure prot 1 :margin 8)
      (grid-col-configure prot 2 :weight 1 :margin 2)
      (grid-pack prot :columns 2 (lrot :colspan 2 :margin-y 10)
                 lx sx ly sy lz sz)

      (grid-col-configure plsrc 1 :margin 8)
      (grid-col-configure plsrc 2 :margin 2 :weight 1)
      (grid-col-configure plsrc 3 :margin 8)
      (grid-col-configure plsrc 4 :margin 2 :weight 1)
      (grid-pack plsrc :columns 4 (llsrc :colspan 4 :margin-y 10)
                 (cblsrc :colspan 2 :margin 2) lred sred
                 ltheta stheta       lgreen sgreen
                 lphi sphi           lblue sblue)

      (grid-row-configure pbottom 1 :margin 8)
      (grid-col-configure pbottom 2 :weight 1)
      (grid-pack pbottom :rows 1 cbwalk lsite keys close)

      (grid-pack win :columns 3
                 (gl-area :colspan 3)
                 (status :colspan 3 :pad-y 5)
                 (pmol :margin 10) (prot :margin 10) (plsrc :margin 10)
                 (pbottom :colspan 3 :margin-x 6))
      (grid-col-configure win 2 :weight 1)
      (grid-col-configure win 3 :weight 1.8)
      (grid-row-configure win 1 :weight 1 :min-size 400)

      (with-multi-accessors
          ((wire-frame checkbutton-checked cbwire)
           (view-rotx range-current rx)
           (view-roty range-current ry)
           (view-rotz range-current rz)
           (show-light-source checkbutton-checked cblsrc)
           (light-theta range-current rtheta)
           (light-phi range-current rphi)
           (light-r range-current rred)
           (light-g range-current rgreen)
           (light-b range-current rblue)
           (walk-mode checkbutton-checked cbwalk))

        (labels
            ((open-help-window ()
               (if help-window
                   (raise help-window)
                   (setf help-window (create-help-window win))))

             (update ()
               (set-text status
                         (format nil " x=~3d° y=~3d° z=~3d° | ϑ=~$ rad φ=~$ rad | rgb=(~$, ~$, ~$) "
                                 view-rotx view-roty view-rotz light-theta light-phi
                                 light-r light-g light-b))
               (setf slices (clamp 2 slices 100))
               (set-text eslices (format nil "~d" slices))
               (redraw gl-area))

             (auto-refresh ()
               (incf counter)
               (when (< (+ last-update internal-time-units-per-second)
                        (get-internal-real-time))
                 (format t "~a frames per second with ~a slices.~%" counter slices)
                 (setf counter 0)
                 (setf last-update (get-internal-real-time)))

               (incf view-rotx-vel (random-interval -.1 .1))
               (incf view-roty-vel (random-interval -.1 .1))
               (incf view-rotz-vel (random-interval -.1 .1))
               (clamp -2 view-rotx-vel 2)
               (clamp -2 view-roty-vel 2)
               (clamp -2 view-rotz-vel 2)
               (setf view-rotx (round (mod (+ view-rotx view-rotx-vel) 360)))
               (setf view-roty (round (mod (+ view-roty view-roty-vel) 360)))
               (setf view-rotz (round (mod (+ view-rotz view-rotz-vel) 360)))

               (incf light-r (random-interval -.02 .02))
               (incf light-g (random-interval -.02 .02))
               (incf light-b (random-interval -.02 .02))

               (update))

             (draw-light-source ()
               (gl:with-pushed-matrix
                 (gl:material :front :ambient (vector light-r light-g light-b 1))
                 (gl:translate (* *light-dist* (cos light-theta) (sin light-phi))
                               (* *light-dist* (sin light-theta) (sin light-phi))
                               (* *light-dist* (cos light-phi)))
                 (glut:solid-sphere 0.1 20 20)))

             (draw-atom (element x y z)
               (gl:with-pushed-matrix
                 (gl:rotate view-rotx 1 0 0)
                 (gl:rotate view-roty 0 1 0)
                 (gl:rotate view-rotz 0 0 1)

                 (gl:material :front :ambient-and-diffuse
                              (case element
                                ((H) #(0.8 0.8 0.8 1))
                                ((O) #(0.8 0.1 0.0 1))
                                ((C) #(0.2 0.2 0.2 1))))

                 (gl:translate x y z)
                 (funcall
                  (if wire-frame #'glut:wire-sphere #'glut:solid-sphere)
                  (case element
                    ((H) 0.7)
                    ((O) 1.0)
                    ((C) 1.2))
                  slices slices))))

          (with-signal cmol :selection-changed (update))
          (with-signal cbwire :toggled (update))
          (with-signal rx :value-changed (update))
          (with-signal ry :value-changed (update))
          (with-signal rz :value-changed (update))
          (with-signal cblsrc :toggled (update))
          (with-signal rtheta :value-changed (update))
          (with-signal rphi :value-changed (update))
          (with-signal rred :value-changed (update))
          (with-signal rgreen :value-changed (update))
          (with-signal rblue :value-changed (update))
          (with-signal eslices :value-entered
            (setf slices (get-value eslices))
            (update))
          (with-objects ()
              ((refresh periodic-lambda
                :interval (/ 1 *frames-per-second*)
                :lambda #'auto-refresh))
            (with-signal cbwalk :toggled
              (if walk-mode
                  (add-event-source refresh)
                  (remove-event-source refresh)))
            (with-event (gl-area destroy-notify-event ())
              (remove-event-source refresh)))
          (with-signal keys :clicked
            (open-help-window))
          (with-signal win :help-window-closed
            (setf help-window nil))
          (with-signal close :clicked
            (close-window win))

          (with-event (gl-area resize-event (width height))
            (gl:viewport 0 0 width height)
            (gl:matrix-mode :projection)
            (gl:load-identity)
            (let ((h (/ height width)))
              (gl:frustum -1 1 (- h) h 9 50))
            (gl:matrix-mode :modelview)
            (gl:load-identity)
            (gl:translate 0 0 -40))

          (with-signal gl-area :draw
            (gl:clear :color-buffer :depth-buffer)
            (gl:light :light0
                      :position (vector
                                 (* *light-dist* (cos light-theta) (sin light-phi))
                                 (* *light-dist* (sin light-theta) (sin light-phi))
                                 (* *light-dist* (cos light-phi))
                                 0))
            (gl:light :light0 :diffuse (vector light-r light-g light-b 1))
            (gl:enable :cull-face :lighting :light0 :depth-test)
            (when show-light-source
              (draw-light-source))
            (dolist (a (cdr (get-selected-item cmol)))
              (apply #'draw-atom a)))

          (with-event (gl-area button-press-event (state button x y))
            (case button
              (1 (setf origrot (list view-rotx view-roty)
                       origclick (list x y)))
              (4 (incf view-rotz *rot-step*))
              (5 (decf view-rotz *rot-step*)))
            (update))

          (with-event (gl-area motion-notify-event (state x y))
            (when (and origrot origclick)
              (setf view-rotx (+ (car origrot) (- y (cadr origclick)))
                    view-roty (+ (cadr origrot) (- x (car origclick))))
              (update)))

          (macrolet
              ((bind-keys (&rest specs)
                 `(progn
                    ,@(loop for (spec . body) in specs collect
                            `(with-registered-key win ',spec key
                               ,@body
                               (update))))))
            (bind-keys
             ((:x)                (incf view-rotx *rot-step*))
             ((:shift :capital-x) (decf view-rotx *rot-step*))
             ((:y)                (incf view-roty *rot-step*))
             ((:shift :capital-y) (decf view-roty *rot-step*))
             ((:z)                (incf view-rotz *rot-step*))
             ((:shift :capital-z) (decf view-rotz *rot-step*))

             ((:t)                (incf light-theta *light-rot-step*))
             ((:shift :capital-t) (decf light-theta *light-rot-step*))
             ((:p)                (incf light-phi *light-rot-step*))
             ((:shift :capital-p) (decf light-phi *light-rot-step*))

             ((:r)                (incf light-r *colour-step*))
             ((:shift :capital-r) (decf light-r *colour-step*))
             ((:g)                (incf light-g *colour-step*))
             ((:shift :capital-g) (decf light-g *colour-step*))
             ((:b)                (incf light-b *colour-step*))
             ((:shift :capital-b) (decf light-b *colour-step*))

             ((:w) (setf walk-mode (not walk-mode)))

             ((:m) (setf wire-frame (not wire-frame)))

             ((:s)                (incf slices))
             ((:shift :capital-s) (decf slices))

             ((:l) (setf show-light-source (not show-light-source)))

             ((:question) (open-help-window))
             ((:shift :question) (open-help-window))

             ((:q) (close-window win))
             ((:escape) (close-window win))))

          (glut:init)
          (update)
          (show win)
          (event-loop))))))
