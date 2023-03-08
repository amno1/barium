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

(defvar +files-legend+
  '((1 "A") (2 "B") (3 "C") (4 "D") (5 "E") (6 "F") (7 "G") (8 "H")))

(defvar +ranks-legend+
  '((1 "1") (2 "2") (3 "3") (4 "4") (5 "5") (6 "6") (7 "7") (8 "8")))

(defvar +starting-pieces+
  `(,@(loop for i from 1 to 8 collect (list +white-pawn+ i 2))
    (,+white-rook+ 1 1)
    (,+white-knight+ 2 1)
    (,+white-bishop+ 3 1)
    (,+white-queen+ 4 1)
    (,+white-king+ 5 1)
    (,+white-bishop+ 6 1)
    (,+white-knight+ 7 1)
    (,+white-rook+ 8 1)

    ,@(loop for i from 1 to 8 collect (list +black-pawn+ i 7))
    (,+black-rook+ 1 8)
    (,+black-knight+ 2 8)
    (,+black-bishop+ 3 8)
    (,+black-queen+ 4 8)
    (,+black-king+ 5 8)
    (,+black-bishop+ 6 8)
    (,+black-knight+ 7 8)
    (,+black-rook+ 8 8)))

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
   (pieces :initform +starting-pieces+)))

(defmethod initialize-instance :around
    ((b chessboard)
     &rest args
     &key (x 0) (y 0)
       (event-flags '(:structure-notify
                      :exposure
                      :enter-window
                      :leave-window)))

  (let ((min-size (+ (* 2 +frame-width+)
                     (* 8 +min-square-len+))))

    (setf (getf args :x) x
          (getf args :y) y
          (getf args :base-width) min-size
          (getf args :base-height) min-size
          (getf args :event-flags) event-flags)
    (apply #'call-next-method (cons b args))))

(defun get-figure-font (pixelsize)
  (get-xft-font (format nil "DejaVu Sans:pixelsize=~A" pixelsize)))

(defmethod initialize-instance :after
    ((b chessboard)
     &key)

  (setf (slot-value b 'label-font) (get-figure-font 12)
        (slot-value b 'figure-font) (get-figure-font (slot-value b 'sq-len))
        (slot-value b 'xft-draw) (xft-draw-create (widget-xwin b))))

(defmethod on-resize ((b chessboard) width height)
  (with-slots (label-font figure-font sq-len frame-width) b
    (let ((board-side (- (min width height) (* 2 +frame-width+))))
      (setf sq-len (truncate (/ board-side 8))
            frame-width (truncate (/ (- (min width height) (* 8 sq-len)) 2))
            figure-font (get-figure-font sq-len)))))

(defun draw-board (b)
  (with-slots ((dw xft-draw) sq-len frame-width) b
    (loop for n from 0 below 64 do
      (multiple-value-bind (row col) (truncate n 8)
        (let ((color (if (= (mod n 2) (mod row 2)) +light-bg+ +dark-bg+))
              (x (+ frame-width (* col sq-len)))
              (y (+ frame-width (* row sq-len))))
          (xft-draw-rect dw color x y sq-len sq-len))))))

(defun draw-legend (b)
  (with-slots ((dw xft-draw) label-font sq-len frame-width) b
    (loop for (col legend) in +files-legend+ do
      (let* ((tex (xft-text-extents label-font legend))
             (text-x (+ frame-width (* (1- col) sq-len)
                        (text-x sq-len tex :center 0)))
             (text-y1 (text-y frame-width tex :bottom +legend-padding+))
             (text-y2 (+ frame-width (* 8 sq-len)
                         (text-y frame-width tex :top +legend-padding+))))
        (xft-draw-string dw label-font #x000000 text-x text-y1 legend)
        (xft-draw-string dw label-font #x000000 text-x text-y2 legend)))

    (loop for (row legend) in +ranks-legend+ do
      (let* ((tex (xft-text-extents label-font legend))
             (text-x1 (text-x frame-width tex :right +legend-padding+))
             (text-x2 (+ frame-width (* 8 sq-len)
                         (text-x frame-width tex :left +legend-padding+)))
             (text-y (+ frame-width (* (- 8 row) sq-len)
                        (text-y sq-len tex :center 0))))
        (xft-draw-string dw label-font #x000000 text-x1 text-y legend)
        (xft-draw-string dw label-font #x000000 text-x2 text-y legend)))))

(defun draw-pieces (b)
  (with-slots ((dw xft-draw) figure-font sq-len frame-width pieces) b
    (loop for (piece c r) in pieces do
      (let* ((tex (xft-text-extents figure-font piece))
             (text-x (text-x sq-len tex :center 0))
             (text-y (text-y sq-len tex :center 0)))
        (xft-draw-string dw figure-font #x000000
                       (+ frame-width (* (1- c) sq-len) text-x)
                       (+ frame-width (* (- 8 r) sq-len) text-y)
                       piece)))))

(defmethod draw ((b chessboard))
  (with-slots ((dw xft-draw)) b
    (xft-draw-rect dw #xffffff 0 0 (get-width b) (get-height b))
    (draw-board b)
    (draw-legend b)
    (draw-pieces b)))

(defmethod %destroy ((b chessboard))
  (with-slots ((dw xft-draw)) b
    (xft-draw-destroy dw))
  (call-next-method))

(define-barium-test test-chessboard ()
  (let* ((top-win (make-instance 'top-window :title "Barium test"))
         (board (make-instance 'chessboard :parent top-win))
         (close (make-instance 'button :parent top-win :text "Close")))

    (grid-attach board 0 0)
    (grid-attach close 1 0)

    (grid-col-configure top-win 0 :weight 1)
    (grid-row-configure top-win 0 :weight 1)

    (bnd close :clicked
      (on-close top-win))

    ;; Trivial example to set cursor
    (set-cursor board :xc-question-arrow #x000000 #xffffff)

    (show top-win)))
