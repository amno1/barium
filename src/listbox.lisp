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

(defclass listbox (canvas kbd-receiver pointer-focus-receiver active-settable
                   hscrollable vscrollable)
  ((font :initarg :font)
   (padding :initarg :padding)
   (item-padding :initarg :item-padding)
   (x-align :initarg :x-align)
   (stripes :initform nil :initarg :stripes)
   (select-mode :initarg :select-mode :reader get-select-mode)
   (items :initform nil :initarg :items :reader get-items)
   (selected :initform nil :initarg :selected)
   (kbd-focused :initform -1 :initarg :kbd-focused)))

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

  (update-base-size lb))

(defun listbox-item-text (item)
  (if (consp item)
      (car item)
      item))

(defun listbox-item-index-by-text (text items)
  (position text items :key #'listbox-item-text :test #'equal))

(defun listbox-items-base-size (cr font item-padding items)
  (select-font cr font)
  (let* ((fex (cairo:font-extents cr))
         (rh (+ (* 2 item-padding) (cairo:font-extents-height fex))))
    (values
     ;; base-width:
     (+ (* 2 item-padding)
        (apply #'max
               (cons 0 (mapcar
                        #'(lambda (it)
                            (line-width cr (listbox-item-text it)))
                        items))))
     ;; base-height:
     (* rh (length items)))))

(defmethod update-base-size ((lb listbox))
  (with-slots (font (p padding) (ip item-padding) items) lb
    (with-cairo (cr lb)
      (multiple-value-bind (bw bh) (listbox-items-base-size cr font ip items)
        (set-base-size lb (+ (* 2 p) bw)
                       (+ (* 2 p) bh))))))

(defmethod draw ((lb listbox))
  (with-slots (font (p padding) (ip item-padding) items selected width height
               x-align stripes background kbd-focused has-kbd-focus
               x-scroll y-scroll) lb
    (with-cairo (cr lb)
      ;; Clear background & draw border
      (set-source-rgb cr background)
      (cairo:paint cr)

      ;; Apply scroll offsets
      (cairo:translate cr (- x-scroll) (- y-scroll))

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
             (rh (+ (* 2 ip) (cairo:font-extents-height fex)))
             (idx-min (max 0 (truncate (/ (- y-scroll p) rh))))
             (idx-max (min (truncate (/ (+ y-scroll height (- p)) rh))
                           (1- (length items)))))
        (loop
          for lst = (nthcdr idx-min items) then (cdr lst)
          for n from idx-min to idx-max do
            (let* ((it (car lst))
                   (w (+ width x-scroll (* -2 p)))
                   (yoff (+ p (* n rh)))
                   (itxt (listbox-item-text it))
                   (tex (cached-text-extents cr itxt))
                   (text-x (text-x width tex x-align (+ p ip)))
                   (bg (cond ((member n sixs) bg-sel)
                             ((not stripes) background)
                             ((= (mod n 2) 0) bg-even)
                             (t bg-odd)))
                   (fg (if (member n sixs) fg-sel fg-txt)))

              ;; Draw item background
              (set-source-rgb cr bg)
              (cairo:rectangle cr p yoff w rh)
              (cairo:fill-path cr)
              ;; Draw item text
              (set-source-rgb cr fg)
              (cairo:move-to cr text-x (+ yoff ip asc))
              (cairo:show-text cr itxt)
              ;; Draw focus indicator
              (when (and has-kbd-focus (= n kbd-focused))
                (draw-focus-indicator cr p yoff w rh fg))))))

    (with-cairo (cr lb)
      (draw-border cr 0 0 width height background p :sunken))))

(defmethod focus-changed-hook ((lb listbox))
  (redraw lb))

(defmethod set-x-scroll :after ((lb listbox) x-scroll)
  (redraw lb))
(defmethod set-y-scroll :after ((lb listbox) y-scroll)
  (redraw lb))

(defmethod set-select-mode ((lb listbox) new-select-mode)
  (with-slots (select-mode selected) lb
    (setf select-mode new-select-mode)
    (set-selected
     lb (ecase select-mode
          (:none nil)
          (:single (if (consp selected) (car selected) selected))
          (:multiple (if (listp selected) selected (list selected)))))))


(defmethod set-items ((lb listbox) items)
  (setf (slot-value lb 'items) items)
  (with-slots (kbd-focused select-mode selected) lb
    (when (< (1- (length items)) kbd-focused)
      (setf kbd-focused -1))
    ;; Drop selected indices beyond the new items
    (set-selected lb (ecase select-mode
                       (:none nil)
                       (:single (when (and selected (< selected (length items)))
                                  selected))
                       (:multiple (remove-if #'(lambda (i) (>= i (length items)))
                                             selected)))))
  (update-base-size lb)
  (redraw lb))


(defmethod get-selected ((lb listbox))
  (with-slots (select-mode selected) lb
    (ecase select-mode
      (:none nil)
      (:single (when (and selected (>= selected 0))
                 selected))
      (:multiple selected))))

(defmethod set-selected ((lb listbox) new-value)
  (with-slots (selected) lb
    (unless (equal selected new-value)
      (setf (slot-value lb 'selected) new-value)
      (emit lb :selection-changed)
      (redraw lb))))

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

(defmethod ensure-row-in-view ((lb listbox) idx)
  (with-slots (font (p padding) (ip item-padding) height y-scroll) lb
    (with-cairo (cr lb)
      (select-font cr font)
      (let* ((fex (cairo:font-extents cr))
             (rh (+ (* 2 ip) (cairo:font-extents-height fex)))
             (item-y (+ p (* idx rh))))
        ;; N.B.: use 0.1 pixels of tolerance for rounding errors
        (when (or (< (+ item-y 0.1) y-scroll)
                  (< (+ height y-scroll 0.1) (+ item-y rh)))
          (set-y-scroll lb (max 0 (- item-y (/ height 2))))
          (emit lb :y-scroll-changed))))))

(defmethod select-up ((lb listbox) state)
  (with-slots (select-mode kbd-focused) lb
    (when (> kbd-focused 0)
      (decf kbd-focused)
      (ensure-row-in-view lb kbd-focused)
      (ecase select-mode
        (:none (set-selected lb nil))
        (:single (set-selected lb kbd-focused))
        (:multiple (when (equal state '(:shift))
                     (extend-selected lb kbd-focused)))))))

(defmethod select-down ((lb listbox) state)
  (with-slots (select-mode kbd-focused items) lb
    (when (< kbd-focused (1- (length items)))
      (incf kbd-focused)
      (ensure-row-in-view lb kbd-focused)
      (ecase select-mode
        (:none (set-selected lb nil))
        (:single (set-selected lb kbd-focused))
        (:multiple (when (equal state '(:shift))
                     (extend-selected lb kbd-focused)))))))

(defmethod on-event ((lb listbox) (e button-press-event))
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
               (setf kbd-focused clicked-idx)
               (ensure-row-in-view lb clicked-idx))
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

(defmethod on-event ((lb listbox) (e key-press-event))
  (with-slots (select-mode selected kbd-focused items) lb
    (with-slots (state keysym) e
      (cond
        ((and (null state) (eq keysym :up))
         (select-up lb state)
         (redraw lb)
         t)
        ((and (null state) (eq keysym :down))
         (select-down lb state)
         (redraw lb)
         t)
        ((and (null state) (eq keysym :space) (eq select-mode :single)
              selected (= kbd-focused selected))
         (set-selected lb nil)
         (redraw lb)
         t)
        ((and (null state) (eq keysym :space) (eq select-mode :single))
         (set-selected lb kbd-focused)
         (redraw lb)
         t)
        ((and (null state) (eq keysym :space) (eq select-mode :multiple))
         (toggle-selected lb kbd-focused)
         (redraw lb)
         t)
        (t nil)))))
