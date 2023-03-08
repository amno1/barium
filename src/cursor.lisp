(in-package #:barium)

;; N.B.: generated from /usr/include/X11/cursorfont.h
(defparameter +xc-cursors-list+
  '(:xc-x-cursor 0
    :xc-arrow 2
    :xc-based-arrow-down 4
    :xc-based-arrow-up 6
    :xc-boat 8
    :xc-bogosity 10
    :xc-bottom-left-corner 12
    :xc-bottom-right-corner 14
    :xc-bottom-side 16
    :xc-bottom-tee 18
    :xc-box-spiral 20
    :xc-center-ptr 22
    :xc-circle 24
    :xc-clock 26
    :xc-coffee-mug 28
    :xc-cross 30
    :xc-cross-reverse 32
    :xc-crosshair 34
    :xc-diamond-cross 36
    :xc-dot 38
    :xc-dotbox 40
    :xc-double-arrow 42
    :xc-draft-large 44
    :xc-draft-small 46
    :xc-draped-box 48
    :xc-exchange 50
    :xc-fleur 52
    :xc-gobbler 54
    :xc-gumby 56
    :xc-hand1 58
    :xc-hand2 60
    :xc-heart 62
    :xc-icon 64
    :xc-iron-cross 66
    :xc-left-ptr 68
    :xc-left-side 70
    :xc-left-tee 72
    :xc-leftbutton 74
    :xc-ll-angle 76
    :xc-lr-angle 78
    :xc-man 80
    :xc-middlebutton 82
    :xc-mouse 84
    :xc-pencil 86
    :xc-pirate 88
    :xc-plus 90
    :xc-question-arrow 92
    :xc-right-ptr 94
    :xc-right-side 96
    :xc-right-tee 98
    :xc-rightbutton 100
    :xc-rtl-logo 102
    :xc-sailboat 104
    :xc-sb-down-arrow 106
    :xc-sb-h-double-arrow 108
    :xc-sb-left-arrow 110
    :xc-sb-right-arrow 112
    :xc-sb-up-arrow 114
    :xc-sb-v-double-arrow 116
    :xc-shuttle 118
    :xc-sizing 120
    :xc-spider 122
    :xc-spraycan 124
    :xc-star 126
    :xc-target 128
    :xc-tcross 130
    :xc-top-left-arrow 132
    :xc-top-left-corner 134
    :xc-top-right-corner 136
    :xc-top-side 138
    :xc-top-tee 140
    :xc-trek 142
    :xc-ul-angle 144
    :xc-umbrella 146
    :xc-ur-angle 148
    :xc-watch 150
    :xc-xterm 152))

(defun set-widget-cursor (widget cursor foreground background)
  (let ((cursor (xlib:create-glyph-cursor
                 :source-font (context-cursor-font *context*)
                 :source-char (or (getf +xc-cursors-list+ cursor) 0)
                 :foreground (make-xlib-color foreground)
                 :background (make-xlib-color background))))
    (setf (xlib:window-cursor (widget-xwin widget)) (xlib:xid cursor))))
