;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

;; The notebook presents a tabbed selector of child widgets (pages),
;; of which only one is visible at any given moment. The tabs
;; (selectors) are also child widgets (labels created by default, but
;; can be arbitrary widgets provided by the client application); see
;; `make-notebook-tab-with-image' for an example.
;;
;; To create a notebook, the children (both tabs and pages) must first
;; be created with their :parent set to the notebook. Then, use the
;; `append-page' method to add pairs of pages and tabs.
;;
;; The notebook will emit the `page-changed' signal whenever the user
;; clicks on a tab to change the current page. Get the current page
;; index via `selected-page'; change it via `set-selected-page'.

;; Not yet implemented:
;; - tabs on sides other than just top: left, right, bottom
;; - scrolling tabs when they do not fit
;; - rearranging tab order via drag&drop

(defclass notebook (canvas)
  ((padding :initarg :padding)
   (tabs :initform nil :initarg :tabs)
   (pages :initform nil :initarg :pages)
   (selected :initform nil :initarg :selected :accessor selected-page)
   (pending-children :initform nil)
   (tab-height :initform 0)))

(defmethod initialize-instance :around
    ((nb notebook)
     &rest args
     &key parent (padding 5)
       (background (get-prop-value :ui.widget.background))
       event-flags)

  (let ((bg (resolve-background background parent))
        (evf (union event-flags '(:button-press-mask
                                  :button-release-mask))))

    (setf (getf args :padding) padding
          (getf args :background) bg
          (getf args :event-flags) evf)
    (apply #'call-next-method nb args)))

(defmethod get-page-count ((nb notebook))
  "Return the current number of pages in the notebook. Pages are accessed
by integer indices between 0 and (1- (get-page-count nb))."
  (with-slots (pages) nb
    (length pages)))

(defmethod valid-index-p ((nb notebook) idx &optional insert)
  (with-slots (pages) nb
    (and (integerp idx)
         (<= 0 idx)
         (or (< idx (length pages))
             (and insert (<= idx (length pages)))))))

(defmethod invalid-index-error ((nb notebook) idx &optional insert)
  (error "Invalid page index ~A, expected integer between [0..~A]"
         idx (if insert
                 (get-page-count nb)
                 (1- (get-page-count nb)))))

(defmethod insert-page ((nb notebook) (page widget) (tab string) idx)
  (with-objects ()
      ((label label :parent nb :text tab :padding 5))
    (insert-page nb page label idx)))

(defmethod insert-page ((nb notebook) (page widget) (tab widget) idx)
  (with-slots (tabs pages selected pending-children (bg background)) nb
    (unless (valid-index-p nb idx t)
      (invalid-index-error nb idx t))
    (unless (member page pending-children)
      (error "Page widget ~A is not a child of the notebook" page))
    (unless (member tab pending-children)
      (error "Tab widget ~A is not a child of the notebook" tab))
    (setf tabs (base:insert-nth tab idx tabs)
          pages (base:insert-nth page idx pages)
          pending-children (delete page (delete tab pending-children)))
    (show tab)
    (unless selected
      (setf selected 0))
    (when (and (<= idx selected) (< selected (1- (get-page-count nb))))
      (incf selected))
    (with-signal (page tab) :base-width-changed
      (update-base-size nb)
      (update-geometry nb))
    (with-signal (page tab) :base-height-changed
      (update-base-size nb)
      (update-geometry nb))
    (update-state-of-tabs-and-pages nb)
    (update-base-size nb)
    (update-geometry nb)))

(defmethod append-page ((nb notebook) (page widget) tab)
  (insert-page nb page tab (get-page-count nb)))

(defmethod delete-page ((nb notebook) idx)
  (with-slots (tabs pages selected (bg background)) nb
    (unless (valid-index-p nb idx)
      (invalid-index-error nb idx))
    (destroy-widget (nth idx tabs))
    (destroy-widget (nth idx pages))
    (with-signal-on-value-change (nb selected :page-changed)
      (setf tabs (base:remove-nth idx tabs)
            pages (base:remove-nth idx pages)
            selected (if (null pages)
                         nil
                         (if (<= idx selected)
                             (max 0 (1- selected))
                             selected))))
    (update-state-of-tabs-and-pages nb)
    (update-base-size nb)
    (update-geometry nb)))

(defmethod (setf selected-page) (new-selected (nb notebook))
  (with-slots (pages tabs (bg background)) nb
    (unless (valid-index-p nb new-selected)
      (invalid-index-error nb new-selected))
    (unless (eql new-selected (slot-value nb 'selected))
      (with-signal-on-value-change (nb selected :page-changed)
        (setf (slot-value nb 'selected) new-selected)
        (update-state-of-tabs-and-pages nb))
      (redraw nb))))

(defmethod set-selected-page ((nb notebook) pageno)
  (setf (selected-page nb) pageno))

(defmethod update-base-size ((nb notebook))
  (with-slots (padding tabs pages tab-height) nb
    (let* ((pws (mapcar #'base-width pages))
           (phs (mapcar #'base-height pages))
           (max-page-width (apply #'max (cons 0 pws)))
           (max-page-height (apply #'max (cons 0 phs)))
           (max-tab-height (apply #'max (cons 0 (mapcar #'base-height tabs)))))
      (setf tab-height max-tab-height)
      (set-base-size nb
                     (+ max-page-width (* 2 padding)) ;; FIXME tabs total width?
                     (+ tab-height max-page-height (* 3 padding))))))

(defmethod update-geometry ((nb notebook))
  (with-slots (width height padding tabs pages tab-height) nb
    (let* ((tab-x padding)
           (page-x padding)
           (page-y (+ tab-height (* 2 padding)))
           (page-width (- width (* 2 padding)))
           (page-height (- height tab-height (* 3 padding))))
      (loop for tab in tabs do
        (let ((tab-y (+ padding (- tab-height (base-height tab)))))
          (setf (slot-value tab 'req-x) tab-x
                (slot-value tab 'req-y) tab-y
                (slot-value tab 'req-width) (base-width tab)
                (slot-value tab 'req-height) (base-height tab))
          (queue-set-geometry tab)
          (incf tab-x (+ padding (base-width tab)))))
      (loop for page in pages do
        (setf (slot-value page 'req-x) page-x
              (slot-value page 'req-y) page-y
              (slot-value page 'req-width) page-width
              (slot-value page 'req-height) page-height)
        (queue-set-geometry page)))))

(defmethod update-state-of-tabs-and-pages ((nb notebook))
  (with-slots (tabs pages selected (bg background)) nb
    (loop for tab in tabs
          for page in pages
          for idx = 0 then (1+ idx) do
            (if (= idx selected)
                (progn
                  (set-background tab bg)
                  (show page))
                (progn
                  (set-background tab (rgb-adjust-lumi bg 0.85))
                  (hide page))))))

(defmethod on-event ((nb notebook) (e resize-event))
  (update-geometry nb))

(defmethod find-tab ((nb notebook) x y)
  (with-slots (tabs) nb
    (loop for tab in tabs do
      (when (and (<= (widget-x tab) x)
                 (< x (+ (widget-x tab) (widget-width tab)))
                 (<= (widget-y tab) y)
                 (< y (+ (widget-y tab) (widget-height tab))))
        (return (position tab tabs))))))

(defmethod on-event ((nb notebook) (e button-press-event))
  (with-slots (tabs) nb
    (with-slots (button x y) e
      (when (= button 1)
        (let ((idx (find-tab nb x y)))
          (when idx
            (set-selected-page nb idx)))))))

(defmethod draw ((nb notebook))
  (with-slots (width height padding tabs pages selected
               tab-height (bg background)) nb
    (with-cairo (cr nb)
      ;; Clear background
      (set-source-rgb cr bg)
      (cairo:paint cr)
      ;; Draw unselected tab borders
      (loop for tab in tabs
            for idx = 0 then (1+ idx) do
              (unless (= idx selected)
                (let* ((tx (widget-x tab))
                       (ty (widget-y tab))
                       (tw (widget-width tab))
                       (th (widget-height tab)))
                  (draw-border cr (- tx 1.5) (- ty 1.5) (+ tw 3) (+ th 3)
                               (rgb-adjust-lumi bg 0.85) 1.5 :raised))))
      ;; Draw page border
      (draw-border cr 0 (+ padding tab-height)
                   width (- height tab-height padding) bg 2.5 :raised)
      ;; Draw selected tab borders
      (when selected
        (let* ((tab (nth selected tabs))
               (tx (widget-x tab))
               (ty (widget-y tab))
               (tw (widget-width tab))
               (th (widget-height tab))
               (light (rgb-adjust-lumi bg *border-light-lumi*)))
          (draw-border cr (- tx 5) (- ty 5) (+ tw 10) (+ th 10) bg 2.5 :raised)
          (set-source-rgb cr light)
          (cairo:rectangle cr (- tx 5) (+ ty th) 2.5 2.5)
          (cairo:fill-path cr)

          (set-source-rgb cr (if (= selected 0) light bg))
          (cairo:rectangle cr (- tx 5) (+ ty th 2.5) 2.5 2.5)
          (cairo:fill-path cr)

          (set-source-rgb cr bg)
          (cairo:rectangle cr (- tx 3) (+ ty th) (+ tw 8) padding))
          (cairo:fill-path cr)))))

(defmethod add-child-hook ((nb notebook) (child widget))
  (with-slots (pending-children) nb
    (push child pending-children)))

(defmethod make-notebook-tab-with-image ((nb notebook) (img image) (text string))
  (with-objects
      ((iw (get-width img))
       (ih (get-height img)))
      ((panel container :parent nb)
       (label label :parent panel :text text :padding 5)
       (canvas canvas :parent panel :width iw :height ih))
    (with-signal panel :draw
      (set-background label (get-background panel))
      (set-background canvas (get-background panel)))
    (with-signal canvas :draw
      (with-cairo (cr canvas)
        (set-source-rgb cr (get-background canvas))
        (cairo:paint cr)
        (let ((x (/ (- (get-width canvas) iw) 2))
              (y (/ (- (get-height canvas) ih) 2)))
          (cairo:set-source-surface cr (get-surface img) x y)
          (cairo:paint cr))))
    (grid-pack panel :rows 1 canvas label)
    panel))
