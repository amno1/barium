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

(defclass chessboard (canvas)
  ((sq-len :initform +min-square-len+)
   (frame-width :initform +frame-width+)
   label-font
   figure-font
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
  (make-font :family "DejaVu Sans" :size pixelsize))

(defmethod initialize-instance :after
    ((b chessboard)
     &key)

  (with-slots (label-font figure-font sq-len) b
    (setf label-font (get-figure-font 12)
          figure-font (get-figure-font sq-len))))

(defmethod on-event ((b chessboard) (e resize-event))
  (with-slots ((width barium::width) (height barium::height)) e
    (with-slots (label-font figure-font sq-len frame-width) b
      (let ((board-side (- (min width height) (* 2 +frame-width+))))
        (setf sq-len (truncate (/ board-side 8))
              frame-width (truncate (/ (- (min width height) (* 8 sq-len)) 2))
              figure-font (get-figure-font sq-len))))))

(defun draw-board (b)
  (with-slots (sq-len frame-width) b
    (with-cairo (cr b)
      (loop for n from 0 below 64 do
        (multiple-value-bind (row col) (truncate n 8)
          (let ((color (if (= (mod n 2) (mod row 2)) +light-bg+ +dark-bg+))
                (x (coerce (+ frame-width (* col sq-len)) 'double-float))
                (y (coerce (+ frame-width (* row sq-len)) 'double-float))
                (sqd (coerce sq-len 'double-float)))
            (set-source-rgb cr color)
            (cairo:rectangle cr x y sqd sqd)
            (cairo:fill-path cr)))))))

(defun draw-legend (b)
  (with-slots (label-font sq-len frame-width) b
    (with-cairo (cr b)
      (select-font cr label-font)
      (set-source-rgb cr #x000000)
      (loop for (col legend) in +files-legend+ do
        (let* ((tex (cairo:text-extents cr legend))
               (text-x (+ frame-width (* (- col 1.0d0) sq-len)
                          (text-x sq-len tex :center 0)))
               (text-y1 (text-y frame-width tex :bottom +legend-padding+))
               (text-y2 (+ frame-width (* 8 sq-len)
                           (text-y frame-width tex :top +legend-padding+))))
          (cairo:move-to cr text-x text-y1)
          (cairo:show-text cr legend)
          (cairo:move-to cr text-x text-y2)
          (cairo:show-text cr legend)))
      (loop for (row legend) in +ranks-legend+ do
        (let* ((tex (cairo:text-extents cr legend))
               (text-x1 (coerce (text-x frame-width tex :right +legend-padding+)
                                'double-float))
               (text-x2 (coerce (+ frame-width (* 8 sq-len)
                                   (text-x frame-width tex :left +legend-padding+))
                                   'double-float))
               (text-y (coerce (+ frame-width (* (- 8 row) sq-len)
                                  (text-y sq-len tex :center 0))
                               'double-float)))
          (cairo:move-to cr text-x1 text-y)
          (cairo:show-text cr legend)
          (cairo:move-to cr text-x2 text-y)
          (cairo:show-text cr legend))))))

(defun draw-pieces (b)
  (with-slots (figure-font sq-len frame-width pieces) b
    (with-cairo (cr b)
      (select-font cr figure-font)
      (loop for (piece c r) in pieces do
        (let* ((up (unicode-figure piece))
               (tex (cairo:text-extents cr up))
               (text-x (coerce (text-x sq-len tex :center 0) 'double-float))
               (text-y (coerce (text-y sq-len tex :center 0) ' double-float))
               (tx (+ frame-width (* (1- c) sq-len) text-x))
               (ty (+ frame-width (* (- 8 r) sq-len) text-y)))
          (cairo:move-to cr tx ty)
          (set-source-rgb cr #xffffff)
          (cairo:show-text cr (unicode-figure (other-color piece)))
          (cairo:move-to cr tx ty)
          (set-source-rgb cr #x000000)
          (cairo:show-text cr up))))))

(defmethod draw ((b chessboard))
  (with-cairo (cr b)
    (set-source-rgb cr #xffffff)
    (cairo:paint cr))
  (draw-board b)
  (draw-legend b)
  (draw-pieces b))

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
