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
  (ba:with-objects ()
      ((win ba:window :transient-for main-win
                      :title "Key bindings | Molecule Viewer")
       (hdr ba:label :parent win :background #xffffe0
                     :text "Key bindings" :x-align :center :padding 20
                     :font (ba:make-font :size 28 :weight :bold))
       (tv ba:textview :parent win :background #xffffe0 :padding 20
                       :font (ba:make-font :family "Liberation Mono" :size 20)
                       :text *help-text* :wrap :none :x-align :left :y-align :top)
       (close ba:button :parent win :text "Dismiss"))

    (ba:grid-col-configure win 1 :weight 1)
    (ba:grid-row-configure win 2 :weight 1)
    (ba:grid-pack win :columns 1 hdr tv close)

    (ba:with-registered-key win '(:escape) key
      (ba:close-window win))
    (ba:with-signal close :clicked
      (ba:close-window win))

    (ba:with-event (win ba:close-event ())
      (ba:emit main-win :help-window-closed))

    (ba:show win)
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
  (ba:with-barium ()
    (ba:with-objects
        ((slices 40)
         (view-rotx-vel 0)
         (view-roty-vel 0)
         (view-rotz-vel 0)
         (last-update 0)
         (counter 0)
         origclick
         origrot
         help-window)
        ((win ba:window :title "Doug Hoyte's Molecule Viewer with Barium")
         (gl-area ba:gl-area :parent win :event-flags '(:button-press-mask
                                                        :button1-motion-mask))
         (status ba:label :parent win :background #x000000 :color #x909090
                          :font (ba:make-font :family "DejaVu Sans Mono" :size 15))

         (pmol ba:container :parent win)
         (lmol ba:label :parent pmol :text "Model"
                        :border-width 1 :border-color #x888888
                        :x-align :center :font (ba:make-font :weight :bold))
         (cmol ba:combobox :parent pmol :text "ethanol" :editable nil
                           :items `(("ethanol" . ,ethanol) ("water" . ,water)))
         (cbwire ba:checkbutton :parent pmol :text "Wire-frame")
         (lslices ba:label :parent pmol :text "Slices:")
         (eslices ba:entry :parent pmol :converter #'ba:entry-convert-integer)

         (prot ba:container :parent win)
         (lrot ba:label :parent prot :text "Rotation"
                        :border-width 1 :border-color #x888888
                        :x-align :center :font (ba:make-font :weight :bold))
         (lx ba:label :parent prot :text "x:")
         (rx ba:range :min 0 :max 370 :step 1 :page 10 :current 180)
         (sx ba:hslider :parent prot :range rx)
         (ly ba:label :parent prot :text "y:")
         (ry ba:range :min 0 :max 370 :step 1 :page 10 :current 180)
         (sy ba:hslider :parent prot :range ry)
         (lz ba:label :parent prot :text "z:")
         (rz ba:range :min 0 :max 370 :step 1 :page 10 :current 180)
         (sz ba:hslider :parent prot :range rz)

         (plsrc ba:container :parent win)
         (llsrc ba:label :parent plsrc :text "Light source"
                         :border-width 1 :border-color #x888888
                         :x-align :center :font (ba:make-font :weight :bold))
         (cblsrc ba:checkbutton :parent plsrc :text "Show")
         (ltheta ba:label :parent plsrc :text "ϑ:" :x-align :right)
         (rtheta ba:range :min 0 :max (* 2 pi) :step 0.01 :page 0 :current 0)
         (stheta ba:hslider :parent plsrc :range rtheta)
         (lphi ba:label :parent plsrc :text "φ:" :x-align :right)
         (rphi ba:range :min 0 :max (* 2 pi) :step 0.01 :page 0 :current 0)
         (sphi ba:hslider :parent plsrc :range rphi)
         (lred ba:label :parent plsrc :text "red:" :x-align :right)
         (rred ba:range :min 0 :max 1.1 :step 0.01 :page 0.1 :current 0.8)
         (sred ba:hslider :parent plsrc :range rred)
         (lgreen ba:label :parent plsrc :text "green:" :x-align :right)
         (rgreen ba:range :min 0 :max 1.1 :step 0.01 :page 0.1 :current 0.8)
         (sgreen ba:hslider :parent plsrc :range rgreen)
         (lblue ba:label :parent plsrc :text "blue:" :x-align :right)
         (rblue ba:range :min 0 :max 1.1 :step 0.01 :page 0.1 :current 0.8)
         (sblue ba:hslider :parent plsrc :range rblue)

         (pbottom ba:container :parent win)
         (cbwalk ba:checkbutton :parent pbottom :text "Random walk")
         (lsite ba:label :parent pbottom :text "tomscii.sig7.se/barium"
                         :color #x606060 :x-align :center)
         (keys ba:button :parent pbottom :text " ? ")
         (close ba:button :parent pbottom :text "Close"))

      (ba:grid-col-configure pmol 1 :margin 6)
      (ba:grid-col-configure pmol 2 :weight 1 :margin 6)
      (ba:grid-pack pmol :columns 2 (lmol :colspan 2 :margin-y 10)
                    (cmol :colspan 2) (cbwire :colspan 2)
                    lslices eslices)

      (ba:grid-col-configure prot 1 :margin 8)
      (ba:grid-col-configure prot 2 :weight 1 :margin 2)
      (ba:grid-pack prot :columns 2 (lrot :colspan 2 :margin-y 10)
                    lx sx ly sy lz sz)

      (ba:grid-col-configure plsrc 1 :margin 8)
      (ba:grid-col-configure plsrc 2 :margin 2 :weight 1)
      (ba:grid-col-configure plsrc 3 :margin 8)
      (ba:grid-col-configure plsrc 4 :margin 2 :weight 1)
      (ba:grid-pack plsrc :columns 4 (llsrc :colspan 4 :margin-y 10)
                    (cblsrc :colspan 2 :margin 2) lred sred
                    ltheta stheta       lgreen sgreen
                    lphi sphi           lblue sblue)

      (ba:grid-row-configure pbottom 1 :margin 8)
      (ba:grid-col-configure pbottom 2 :weight 1)
      (ba:grid-pack pbottom :rows 1 cbwalk lsite keys close)

      (ba:grid-pack win :columns 3
                    (gl-area :colspan 3)
                    (status :colspan 3 :pad-y 5)
                    (pmol :margin 10) (prot :margin 10) (plsrc :margin 10)
                    (pbottom :colspan 3 :margin-x 6))
      (ba:grid-col-configure win 2 :weight 1)
      (ba:grid-col-configure win 3 :weight 1.8)
      (ba:grid-row-configure win 1 :weight 1 :min-size 400)

      (base:with-multi-accessors
          ((wire-frame ba:checkbutton-checked cbwire)
           (view-rotx ba:range-current rx)
           (view-roty ba:range-current ry)
           (view-rotz ba:range-current rz)
           (show-light-source ba:checkbutton-checked cblsrc)
           (light-theta ba:range-current rtheta)
           (light-phi ba:range-current rphi)
           (light-r ba:range-current rred)
           (light-g ba:range-current rgreen)
           (light-b ba:range-current rblue)
           (walk-mode ba:checkbutton-checked cbwalk))

        (labels
            ((open-help-window ()
               (ba:singleton-window help-window (create-help-window win)))

             (update ()
               (ba:set-text
                status
                (format nil " x=~3d° y=~3d° z=~3d° | ϑ=~$ rad φ=~$ rad | rgb=(~$, ~$, ~$) "
                        view-rotx view-roty view-rotz light-theta light-phi
                        light-r light-g light-b))
               (setf slices (base:clamp 2 slices 100))
               (ba:set-text eslices (format nil "~d" slices))
               (ba:redraw gl-area))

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
               (base:clamp -2 view-rotx-vel 2)
               (base:clamp -2 view-roty-vel 2)
               (base:clamp -2 view-rotz-vel 2)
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

          (ba:with-signal cmol :selection-changed (update))
          (ba:with-signal cbwire :toggled (update))
          (ba:with-signal rx :value-changed (update))
          (ba:with-signal ry :value-changed (update))
          (ba:with-signal rz :value-changed (update))
          (ba:with-signal cblsrc :toggled (update))
          (ba:with-signal rtheta :value-changed (update))
          (ba:with-signal rphi :value-changed (update))
          (ba:with-signal rred :value-changed (update))
          (ba:with-signal rgreen :value-changed (update))
          (ba:with-signal rblue :value-changed (update))
          (ba:with-signal eslices :value-entered
            (setf slices (ba:get-value eslices))
            (update))
          (ba:with-objects ()
              ((refresh base:periodic-lambda
                :interval (/ 1 ba:*frames-per-second*)
                :lambda #'auto-refresh))
            (ba:with-signal cbwalk :toggled
              (if walk-mode
                  (ba:add-event-source refresh)
                  (ba:remove-event-source refresh)))
            (ba:with-event (gl-area ba:destroy-notify-event ())
              (ba:remove-event-source refresh)))
          (ba:with-signal keys :clicked
            (open-help-window))
          (ba:with-signal win :help-window-closed
            (setf help-window nil))
          (ba:with-signal close :clicked
            (ba:close-window win))

          (ba:with-event (gl-area ba:resize-event (width height))
            (gl:viewport 0 0 width height)
            (gl:matrix-mode :projection)
            (gl:load-identity)
            (let ((h (/ height width)))
              (gl:frustum -1 1 (- h) h 9 50))
            (gl:matrix-mode :modelview)
            (gl:load-identity)
            (gl:translate 0 0 -40))

          (ba:with-signal gl-area :draw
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
            (dolist (a (cdr (ba:get-selected-item cmol)))
              (apply #'draw-atom a)))

          (ba:with-event (gl-area ba:button-press-event (state button x y))
            (case button
              (1 (setf origrot (list view-rotx view-roty)
                       origclick (list x y)))
              (4 (incf view-rotz *rot-step*))
              (5 (decf view-rotz *rot-step*)))
            (update))

          (ba:with-event (gl-area ba:motion-notify-event (state x y))
            (when (and origrot origclick)
              (setf view-rotx (+ (car origrot) (- y (cadr origclick)))
                    view-roty (+ (cadr origrot) (- x (car origclick))))
              (update)))

          (macrolet
              ((bind-keys (&rest specs)
                 `(progn
                    ,@(loop for (spec . body) in specs collect
                            `(ba:with-registered-key win ',spec key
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

             ((:q) (ba:close-window win))
             ((:escape) (ba:close-window win))))

          (glut:init)
          (update)
          (ba:show win)
          (ba:event-loop))))))
