;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; The combobox is a composite widget: it is built on an entry
;; and a popup containing a listbox, triggered by a button.
;; The entry contents can be manually editable or only changeable
;; via list selection. The default is editable; pass `:editable nil'
;; for a read-only entry field.

;; Not yet implemented:
;; - vertically scrolled listbox in case of too many items
;; - popup listbox above (not below) entry if it would be partially off-screen

(defclass combobox (canvas)
  ((font :initarg :font)
   (padding :initarg :padding)
   (item-padding :initarg :item-padding)
   (x-align :initarg :x-align :reader get-x-align)
   (editable :initarg :editable :reader get-editable)
   (items :initform nil :initarg :items :reader get-items)
   (selected :initform nil :reader get-selected)
   (entry :reader combobox-entry)
   (button :reader combobox-button)))

(defmethod initialize-instance :around
    ((cb combobox)
     &rest args
     &key (font (get-prop-value :ui.entry.font))
       (padding 2) (item-padding 1) (text "") (x-align :left)
       (editable t) (active t))

  (setf (getf args :font) font
        (getf args :padding) padding
        (getf args :item-padding) item-padding
        (getf args :text) text
        (getf args :x-align) x-align
        (getf args :editable) editable
        (getf args :active) active)
  (apply #'call-next-method cb args))

(defmethod initialize-instance :after
    ((cb combobox)
     &key font padding text x-align converter active)

  (with-slots (entry button editable selected items) cb
    (setf entry
          (make-instance
           'entry :parent cb :x 0 :y 0 :font font :text text
                  :padding padding :x-align x-align :converter converter
                  :kbd-focus-enabled editable :active active)
          button
          (make-instance
           'button :parent cb :x (base-width entry) :y 0 :figure :arrow-down
                   :width (base-height entry) :height (base-height entry)
                   :active active))

    (let ((sel-idx (or (listbox-item-index-by-text (get-text entry) items) -1)))
      (setf selected (when (>= sel-idx 0) sel-idx)))

    ;; Popup list window on several events:
    (with-signal button :clicked
      (combobox-popup cb))
    (with-event (button key-press-event (state keysym))
      (when (and (null state) (eq keysym :down))
        (combobox-popup cb)))
    (with-event (entry key-press-event (state keysym))
      (when (and (null state) (eq keysym :down))
        (combobox-popup cb)))
    (with-event (entry button-release-event (state button))
      ;; N.B.: button-release-event because button-press-event is blocked
      ;; by kbd-receiver unless kbd-focus-enabled (aka, for us, editable).
      (cond
        ((and (not editable) (equal state '(:button1)) (= button 1))
         (combobox-popup cb))
        ;; Handle mouse wheel on non-editable entry:
        ((and (not editable) (equal state '(:button4)) (= button 4))
         (let ((sel-idx (listbox-item-index-by-text (get-text entry) items)))
           (when (and sel-idx (> sel-idx 0))
             (setf selected (1- sel-idx))
             (set-text entry (listbox-item-text (get-selected-item cb)))
             (emit cb :selection-changed))))
        ((and (not editable) (equal state '(:button5)) (= button 5))
         (let ((sel-idx (listbox-item-index-by-text (get-text entry) items)))
           (when (and sel-idx (< sel-idx (1- (length items))))
             (setf selected (1+ sel-idx))
             (set-text entry (listbox-item-text (get-selected-item cb)))
             (emit cb :selection-changed))))))

    ;; Relay entry signals for convenience:
    (with-signal entry :value-entered
      (emit cb :value-entered))
    (with-signal entry :text-changed
      (emit cb :text-changed))

    ;; Keep base size up-to-date in case entry changes it:
    (with-signal entry :base-width-changed
      (update-base-size cb))
    (with-signal entry :base-height-changed
      (update-base-size cb))

    (show entry)
    (show button))

  (update-base-size cb))

(defmethod update-base-size ((cb combobox))
  (with-slots (font entry button (ip item-padding) items) cb
    (with-cairo (cr cb)
      (multiple-value-bind (bw bh) (listbox-items-base-size cr font ip items)
        (declare (ignore bh))
        (set-base-size cb (+ (max (+ 2 bw) (base-width entry))
                             (base-height entry))
                       (base-height entry))))))

(defmethod combobox-popup ((cb combobox))
  (with-slots (font width height (p padding) (ip item-padding) x-align
               items entry selected) cb
    (with-objects
        (kbd-mode
         (sel-idx (or (listbox-item-index-by-text (get-text entry) items) -1)))
        ((popup window :popup-for cb :x 0 :y height :width width
                       :background #x000000)
         (lb listbox :parent popup :x 1 :y 1 :width (- width 2)
                     :font font :padding 0 :item-padding ip :items items
                     :x-align x-align :selected sel-idx :kbd-focused sel-idx))

      (set-height popup (+ (base-height lb) 2))
      (setf selected (when (>= sel-idx 0) sel-idx))

      (labels
          ((close-popup ()
             (when popup
               (close-window popup)
               (setf popup nil)))
           (finish-popup ()
             (let ((new-selected (get-selected lb)))
               (close-popup)
               (when (not (equal new-selected selected))
                 (setf selected new-selected)
                 (when selected
                   (set-text entry (listbox-item-text (get-selected-item cb)))
                   (emit cb :selection-changed))))))

        (with-signal lb :selection-changed
          (unless kbd-mode
            (when (get-selected lb)
              (finish-popup))))

        (with-event (lb key-press-event (state keysym))
          (cond
            ((or (eq keysym :return) (eq keysym :space))
             (with-slots (kbd-focused) lb
               (set-selected lb kbd-focused)
               (finish-popup)))
            ((eq keysym :escape)
             (close-popup))))

        (with-event (lb button-press-event (state button))
          (when (= button 1)
            (finish-popup)))

        (with-event (popup key-press-event (state keysym))
          (setf kbd-mode t)
          (cond
            ((eq keysym :down)
             (select-down lb state))
            ((eq keysym :up)
             (select-up lb state))
            ((or (eq keysym :return) (eq keysym :space))
             (finish-popup))
            ((eq keysym :escape)
             (close-popup))))

        (with-event (popup button-release-event (button x y))
          ;; N.B.: button-release-event b/c we use that event above (see note)
          ;; and using button-press-event here would cause weirdness.
          (close-popup)))

      (show popup))))

(defmethod on-event ((cb combobox) (e resize-event))
  (with-slots (entry button) cb
    (with-slots (width height) e
      (let* ((bh (base-height entry))
             (ew (max bh (- width bh))))
        (resize entry ew height)
        (move button ew 0)
        (resize button bh height)))))

(defmethod get-text ((cb combobox))
  (with-slots (entry) cb
    (get-text entry)))

(defmethod set-text ((cb combobox) text)
  (with-slots (entry) cb
    (set-text entry text)))

(defmethod get-value ((cb combobox))
  (with-slots (entry) cb
    (get-value entry)))

(defmethod set-selected ((cb combobox) new-selected)
  (with-slots (entry selected) cb
    (unless (eql new-selected selected)
      (setf selected new-selected)
      (when selected
        (set-text entry (listbox-item-text (get-selected-item cb))))
      (emit cb :selection-changed))))

(defmethod get-selected-item ((cb combobox))
  (with-slots (items selected) cb
    (when selected
      (nth selected items))))

(defmethod set-items ((cb combobox) items)
  (setf (slot-value cb 'items) items)
  (update-base-size cb))

(defmethod set-x-align ((cb combobox) new-value)
  (with-slots (entry x-align) cb
    (setf x-align new-value)
    (set-x-align entry new-value)))

(defmethod set-editable ((cb combobox) new-value)
  (with-slots (entry editable) cb
    (setf editable new-value
          (kbd-focus-enabled entry) editable)))

(defmethod set-active ((cb combobox) value)
  (with-slots (entry button) cb
    (set-active entry value)
    (set-active button value)))
