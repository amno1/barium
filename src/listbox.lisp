;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; The listbox presents the user with a list of items. It is entirely
;; up to the application to manage this list via regular CL functions;
;; there is no item manipulation API other than getting a reference to
;; this list. Items are expected to be strings; as a special case,
;; items can also be cons cells with their car containing the string
;; to display in the list. This way, arbitrary data can be bound to
;; each selectable item.
;;
;; `select-mode' can be one of :none, :single and :multiple.
;; Accordingly, `selected' is either nil, a single index, or a list of
;; indices. This slot is also settable to programmatically control the
;; selection.
;;
;; The base-size of the listbox widget is controlled by its
;; contents. If you want a scrollable listbox in a constrained amount
;; of space, put it in a scrollbox.

(defclass listbox (canvas kbd-receiver pointer-focus-receiver)
  ((font :initarg :font)
   (padding :initarg :padding)
   (item-padding :initarg :item-padding)
   (x-align :initarg :x-align)
   (stripes :initform nil :initarg :stripes)
   (select-mode :initarg :select-mode)
   (items :initform nil :initarg :items)
   (selected :initform nil :initarg :selected)
   (kbd-focused :initform 0)))

(defmethod initialize-instance :around
    ((lb listbox)
     &rest args
     &key (font (get-prop-value :ui.listbox.font))
       (padding 2) (item-padding 1) (x-align :left) (select-mode :single)
       (background (get-prop-value :ui.listbox.background)))

  (setf (getf args :font) font
        (getf args :padding) padding
        (getf args :item-padding) item-padding
        (getf args :x-align) x-align
        (getf args :select-mode) select-mode
        (getf args :background) background)
  (apply #'call-next-method lb args))

(defmethod initialize-instance :after
    ((lb listbox)
     &key)
  (with-slots (font (p padding) (ip item-padding) items) lb
    (with-cairo (cr lb)
      (select-font cr font)
      (let* ((fex (cairo:font-extents cr))
             (rh (+ (* 2 ip) (cairo:font-extents-height fex)))
             (maxw (apply #'max
                          (mapcar
                           #'(lambda (it)
                               (cairo:text-extents-x-advance
                                (cairo:text-extents
                                 cr (if (consp it) (car it) it))))
                           items))))
        (setf (base-width lb) (truncate (+ (* 2 p) (* 2 ip) maxw))
              (base-height lb) (truncate (+ (* 2 p) (* rh (length items)))))))))

(defmethod draw ((lb listbox))
  (with-slots (font (p padding) (ip item-padding) items selected width height
               x-align stripes background kbd-focused has-kbd-focus) lb
    (with-cairo (cr lb)
      ;; Clear background & draw border
      (set-source-rgb cr background)
      (cairo:paint cr)
      (draw-border cr 0 0 width height background p :sunken)

      ;; Render items
      (select-font cr font)
      (let* ((sixs (if (listp selected) selected (list selected)))
             (bg-even (get-prop-value :ui.listbox.bg-even-rows))
             (bg-odd (get-prop-value :ui.listbox.bg-odd-rows))
             (bg-sel (if (has-pointer-focus lb)
                         (get-prop-value :ui.listbox.bg-selected)
                         (get-prop-value :ui.listbox.bg-inactive)))
             (fg-txt (get-prop-value :ui.listbox.text-color))
             (fg-sel (get-prop-value :ui.listbox.text-selected))
             (fex (cairo:font-extents cr))
             (asc (cairo:font-extents-ascent fex))
             (rh (+ (* 2 ip) (cairo:font-extents-height fex))))
        (loop
          for it in items
          for n = 0 then (1+ n) do
            (let* ((w (- width (* 2 p)))
                   (yoff (+ p (* n rh)))
                   (itxt (if (consp it) (car it) it))
                   (tex (cairo:text-extents cr itxt))
                   (text-x (text-x width tex x-align (+ p ip)))
                   (bg (cond ((member n sixs) bg-sel)
                             ((not stripes) background)
                             ((= (mod n 2) 0) bg-even)
                             (t bg-odd)))
                   (fg (if (member n sixs) fg-sel fg-txt)))
              (set-source-rgb cr bg)
              (cairo:rectangle cr p yoff w rh)
              (cairo:fill-path cr)

              (set-source-rgb cr fg)
              (cairo:move-to cr text-x (+ yoff ip asc))
              (cairo:show-text cr itxt)

              (when (and has-kbd-focus (= n kbd-focused))
                (draw-focus-indicator cr p yoff w rh fg))))))))

(defmethod focus-changed-hook ((lb listbox))
  (redraw lb))

(defmethod get-select-mode ((lb listbox))
  (slot-value lb 'select-mode))

(defmethod set-select-mode ((lb listbox) new-select-mode)
  (with-slots (select-mode selected) lb
    (setf select-mode new-select-mode)
    (setf (listbox-selected lb)
          (ecase select-mode
            (:none nil)
            (:single (if (consp selected) (car selected) selected))
            (:multiple (if (listp selected) selected (list selected)))))))


(defmethod get-items ((lb listbox))
  (slot-value lb 'items))

(defmethod set-items ((lb listbox) items)
  (setf (slot-value lb 'items) items))


(defmethod get-selected ((lb listbox))
  (slot-value lb 'selected))

(defmethod (setf listbox-selected) (new-selected (lb listbox))
  (with-slots (selected) lb
    (unless (equal selected new-selected)
      (setf (slot-value lb 'selected) new-selected)
      (emit lb :selection-changed)
      (redraw lb))))

(defmethod set-selected ((lb listbox) selected)
  (setf (listbox-selected lb) selected))

(defmethod toggle-selected ((lb listbox) idx)
  (with-slots (select-mode selected) lb
    (unless (eq select-mode :multiple)
      (error "Only use this in select-mode :multiple"))
    (set-selected
     lb (if (member idx selected)
            (remove idx selected)
            (sort (union selected (list idx)) #'<)))))

(defmethod extend-selected ((lb listbox) idx)
  (with-slots (select-mode selected) lb
    (unless (eq select-mode :multiple)
      (error "Only use this in select-mode :multiple"))
    (let* ((sel (cons idx selected))
           (mins (apply #'min sel))
           (maxs (apply #'max sel)))
      (set-selected lb (loop for i from mins to maxs collect i)))))

(defmethod select-up ((lb listbox) state)
  (with-slots (select-mode kbd-focused) lb
    (when (> kbd-focused 0)
      (decf kbd-focused)
      (ecase select-mode
        (:none (set-selected lb nil))
        (:single (set-selected lb kbd-focused))
        (:multiple (when (equal state '(:shift))
                     (extend-selected lb kbd-focused)))))))

(defmethod select-down ((lb listbox) state)
  (with-slots (select-mode kbd-focused items) lb
    (when (< kbd-focused (1- (length items)))
      (incf kbd-focused)
      (ecase select-mode
        (:none (set-selected lb nil))
        (:single (set-selected lb kbd-focused))
        (:multiple (when (equal state '(:shift))
                     (extend-selected lb kbd-focused)))))))

(defmethod on-event :before ((lb listbox) (e button-press-event))
  (with-slots (y-scroll font (p padding) (ip item-padding) select-mode selected
               kbd-focused items) lb
    (with-slots (state button y) e
      (cond
        ((= button 4)
         (select-up lb state))
        ((= button 5)
         (select-down lb state))
        (t
         (with-cairo (cr lb)
           (select-font cr font)
           (let* ((fex (cairo:font-extents cr))
                  (rh (+ (* 2 ip) (cairo:font-extents-height fex)))
                  (cy (+ y y-scroll (- p)))
                  (clicked-idx (truncate (/ cy rh))))
             (when (< clicked-idx (length items))
               (setf kbd-focused clicked-idx))
             (cond
               ;; click past items - clear selection
               ((>= clicked-idx (length items))
                (set-selected lb nil))
               ;; no selection allowed
               ((eq select-mode :none)
                (set-selected lb nil))
               ;; select single item regardless of state
               ((eq select-mode :single)
                (set-selected lb clicked-idx))
               ;; multiple selection - branch based on state
               ((null state)
                (set-selected lb (list clicked-idx)))
               ((and (equal state '(:shift)) (null selected))
                (set-selected lb (list clicked-idx)))
               ((and (equal state '(:shift)))
                (extend-selected lb clicked-idx))
               ((equal state '(:control))
                (toggle-selected lb clicked-idx)))))))))
  (redraw lb))

(defmethod on-event :before ((lb listbox) (e key-press-event))
  (with-slots (select-mode selected kbd-focused items) lb
    (with-slots (state keysym) e
      (cond
        ((eq keysym :up)
         (select-up lb state))
        ((eq keysym :down)
         (select-down lb state))
        ((and (null state) (eq keysym :space) (eq select-mode :single)
              selected (= kbd-focused selected))
         (set-selected lb nil))
        ((and (null state) (eq keysym :space) (eq select-mode :single))
         (set-selected lb kbd-focused))
        ((and (null state) (eq keysym :space) (eq select-mode :multiple))
         (toggle-selected lb kbd-focused)))))
  (redraw lb))
