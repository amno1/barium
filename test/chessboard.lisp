(in-package #:barium-test)

;; Demonstration of ad-hoc subclassing of widget by user

;; Regular Unicode Chess symbols (part of Miscellaneous symbols, U+2654..U+265F)
(defvar +white-king+   "♔")
(defvar +white-queen+  "♕")
(defvar +white-rook+   "♖")
(defvar +white-bishop+ "♗")
(defvar +white-knight+ "♘")
(defvar +white-pawn+   "♙")

(defvar +black-king+   "♚")
(defvar +black-queen+  "♛")
(defvar +black-rook+   "♜")
(defvar +black-bishop+ "♝")
(defvar +black-knight+ "♞")
(defvar +black-pawn+   "♟")

(defun unicode-figure (ch)
  (cdr (assoc ch `((#\K . ,+white-king+)
                   (#\Q . ,+white-queen+)
                   (#\R . ,+white-rook+)
                   (#\B . ,+white-bishop+)
                   (#\N . ,+white-knight+)
                   (#\P . ,+white-pawn+)

                   (#\k . ,+black-king+)
                   (#\q . ,+black-queen+)
                   (#\r . ,+black-rook+)
                   (#\b . ,+black-bishop+)
                   (#\n . ,+black-knight+)
                   (#\p . ,+black-pawn+)))))

;; https://en.wikipedia.org/wiki/Forsyth%E2%80%93Edwards_Notation
;(defvar +board+ "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1")
;(defvar +board+ "rnbqkbnr/pppppppp/8/8/4P3/8/PPPP1PPP/RNBQKBNR b KQkq e3 0 1")
;(defvar +board+ "rnbqkbnr/pp1ppppp/8/2p5/4P3/8/PPPP1PPP/RNBQKBNR w KQkq c6 0 2")
(defvar +board+ "rnbqkbnr/pp1ppppp/8/2p5/4P3/5N2/PPPP1PPP/RNBQKB1R b KQkq - 1 2")

(defun fen-file-increment (ch)
  (if (char< #\0 ch #\9)
      (- (char-code ch) (char-code #\0))
      1))

(defun fen-rank-to-pieces (r fen-rank)
  (loop for ch across fen-rank
        for f = (fen-file-increment ch) then (+ f (fen-file-increment ch))
        unless (char< #\0 ch #\9)
          collect (list ch f r)))

(defun fen-to-pieces (fen)
  (let* ((placement (first (ba::strtok fen #\Space)))
         (ranks (ba::strtok placement #\/)))
    (mapcan #'fen-rank-to-pieces '(8 7 6 5 4 3 2 1) ranks)))

(defun other-color (ch)
  (if (find ch "KQRBNP")
      (char-downcase ch)
      (char-upcase ch)))

(defvar +files-legend+
  '((1 "A") (2 "B") (3 "C") (4 "D") (5 "E") (6 "F") (7 "G") (8 "H")))

(defvar +ranks-legend+
  '((1 "1") (2 "2") (3 "3") (4 "4") (5 "5") (6 "6") (7 "7") (8 "8")))

(defvar +frame-width+ 20)
(defvar +min-square-len+ 40)
(defvar +legend-padding+ 5)
(defvar +dark-bg+ #xb5876b)
(defvar +light-bg+ #xf0dec7)

(defclass chessboard (widget)
  ((sq-len :initform +min-square-len+)
   (frame-width :initform +frame-width+)
   label-font
   figure-font
   xft-draw
   (pieces :initform (fen-to-pieces +board+))))

(defmethod initialize-instance :around
    ((b chessboard)
     &rest args
     &key (x 0) (y 0)
       (event-flags '(:structure-notify-mask
                      :exposure-mask
                      :enter-window-mask
                      :leave-window-mask)))

  (let ((min-size (+ (* 2 +frame-width+)
                     (* 8 +min-square-len+))))

    (setf (getf args :x) x
          (getf args :y) y
          (getf args :base-width) min-size
          (getf args :base-height) min-size
          (getf args :event-flags) event-flags)
    (apply #'call-next-method b args)))

(defun get-figure-font (pixelsize)
  (get-xft-font (format nil "DejaVu Sans:pixelsize=~A" pixelsize)))

(defmethod initialize-instance :after
    ((b chessboard)
     &key)

  (setf (slot-value b 'label-font) (get-figure-font 12)
        (slot-value b 'figure-font) (get-figure-font (slot-value b 'sq-len))
        (slot-value b 'xft-draw) (xft:draw-create (ba::context-dpy ba::*context*)
                                                  (widget-xwin b))))

(defmethod on-event ((b chessboard) (e resize-event))
  (with-slots ((width barium::width) (height barium::height)) e
    (with-slots (label-font figure-font sq-len frame-width) b
      (let ((board-side (- (min width height) (* 2 +frame-width+))))
        (setf sq-len (truncate (/ board-side 8))
              frame-width (truncate (/ (- (min width height) (* 8 sq-len)) 2))
              figure-font (get-figure-font sq-len))))))

(defun draw-board (b)
  (with-slots ((dw xft-draw) sq-len frame-width) b
    (loop for n from 0 below 64 do
      (multiple-value-bind (row col) (truncate n 8)
        (let ((color (if (= (mod n 2) (mod row 2)) +light-bg+ +dark-bg+))
              (x (+ frame-width (* col sq-len)))
              (y (+ frame-width (* row sq-len))))
          (xft:draw-rect dw color x y sq-len sq-len))))))

(defun draw-legend (b)
  (with-slots ((dw xft-draw) label-font sq-len frame-width) b
    (loop for (col legend) in +files-legend+ do
      (let* ((dpy (ba::context-dpy ba::*context*))
             (tex (xft:text-extents dpy label-font legend))
             (text-x (+ frame-width (* (1- col) sq-len)
                        (text-x sq-len tex :center 0)))
             (text-y1 (text-y frame-width tex :bottom +legend-padding+))
             (text-y2 (+ frame-width (* 8 sq-len)
                         (text-y frame-width tex :top +legend-padding+))))
        (xft:draw-string dw label-font #x000000 text-x text-y1 legend)
        (xft:draw-string dw label-font #x000000 text-x text-y2 legend)))

    (loop for (row legend) in +ranks-legend+ do
      (let* ((dpy (ba::context-dpy ba::*context*))
             (tex (xft:text-extents dpy label-font legend))
             (text-x1 (text-x frame-width tex :right +legend-padding+))
             (text-x2 (+ frame-width (* 8 sq-len)
                         (text-x frame-width tex :left +legend-padding+)))
             (text-y (+ frame-width (* (- 8 row) sq-len)
                        (text-y sq-len tex :center 0))))
        (xft:draw-string dw label-font #x000000 text-x1 text-y legend)
        (xft:draw-string dw label-font #x000000 text-x2 text-y legend)))))

(defun draw-pieces (b)
  (with-slots ((dw xft-draw) figure-font sq-len frame-width pieces) b
    (loop for (piece c r) in pieces do
      (let* ((up (unicode-figure piece))
             (dpy (ba::context-dpy ba::*context*))
             (tex (xft:text-extents dpy figure-font up))
             (text-x (text-x sq-len tex :center 0))
             (text-y (text-y sq-len tex :center 0)))
        (xft:draw-string dw figure-font #xffffff
                         (+ frame-width (* (1- c) sq-len) text-x)
                         (+ frame-width (* (- 8 r) sq-len) text-y)
                         (unicode-figure (other-color piece)))
        (xft:draw-string dw figure-font #x000000
                         (+ frame-width (* (1- c) sq-len) text-x)
                         (+ frame-width (* (- 8 r) sq-len) text-y)
                         up)))))

(defmethod draw ((b chessboard))
  (with-slots ((dw xft-draw)) b
    (xft:draw-rect dw #xffffff 0 0 (get-width b) (get-height b))
    (draw-board b)
    (draw-legend b)
    (draw-pieces b)))

(defmethod %destroy ((b chessboard))
  (with-slots ((dw xft-draw)) b
    (xft:draw-destroy dw))
  (call-next-method))

(define-barium-test test-chessboard ()
  (let* ((top-win (make-instance 'top-window :title "Barium test"))
         (board (make-instance 'chessboard :parent top-win))
         (close (make-instance 'button :parent top-win :text "Close")))

    (grid-attach board 0 0)
    (grid-attach close 1 0)

    (grid-col-configure top-win 0 :weight 1)
    (grid-row-configure top-win 0 :weight 1)

    (with-signal close :clicked
      (close-window top-win))

    ;; Trivial example to set cursor
    (set-cursor board :xc-question-arrow)

    (show top-win)))
