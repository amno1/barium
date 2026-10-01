;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium)

(defun popup-choice-dialog (parent fg-color bg-color text &rest choices)
  "Pop up a dialog on parent with the given colors and text. Present the user
with clickable choices (buttons) below the text. Each choice is a pair of &rest
arguments: a string to put on the button and a lambda to invoke in case the user
clicked on that choice. These lambdas should contain whatever continuation is
appropriate for each choice. The easy way is to emit signals on a main widget
to be bound to in other parts of the program."
  (with-objects
      ((qp (xlib:query-pointer *dpy* (widget-xwin parent))))
      ((popup window :popup-for parent :x (getf qp :win-x) :y (getf qp :win-y)
                     :border-width 5 :border-color bg-color)
       (tv textview :parent popup :text text :x-align :center :padding 10
                    :wrap :none :background bg-color :color fg-color))

    (with-event (popup button-press-event (button x y))
      (declare (ignore button x y))
      (setf qp (xlib:query-pointer *dpy* (widget-xwin parent)))
      (set-x popup (getf qp :root-x))
      (set-y popup (getf qp :root-y)))

    (grid-attach tv 1 1 :colspan (/ (length choices) 2))
    (loop for btxt in choices by #'cddr
          for bfn in (cdr choices) by #'cddr
          for col = 1 then (1+ col) do
            (let ((btn (make-instance 'button :parent popup :text btxt))
                  (fn bfn))
              (with-signal btn :clicked
                (close-window popup)
                ;; N.B.: invoke handler asynchronously so the popup
                ;; will already be closed and X input grab released,
                ;; should the handler crash...
                (add-event-source (base:make-deferred-lambda (1/20)
                                    (when fn
                                      (funcall fn)))))
              (grid-attach btn 2 col)
              (grid-col-configure popup col :weight 1)))

    (show popup)))

(defun popup-validation-failure (client text)
  "Pop up an error text under the given client widget. The popup will disappear
on the next mouse click or keypress, and the client widget will receive focus."
  (with-objects
      ((parent (widget-parent client)))
      ((popup window :popup-for parent
                     :x (widget-x client)
                     :y (+ (widget-y client) (widget-height client))
                     :base-width (widget-width client) :height 30
                     :border-width 5 :border-color #xff0000
                     :background #xff0000)
       (label label :parent popup :text text :x-align :center :padding 5
                    :background #xff0000 :color #xffffff))

    (grid-attach label 1 1)

    (with-event (popup button-press-event ())
      (close-window popup))

    (with-event (popup key-press-event ())
      (close-window popup))

    (show popup)))

(defmacro singleton-window (win-var open-form)
  "Open a window via evaluating `open-form' and save it to the variable
`win-var', but only if it is not already set. Else, raise the already
opened window."
  `(if ,win-var
       (raise ,win-var)
       (setf ,win-var ,open-form)))

(defun message-dialog (owner &rest args
                       &key width height (title "Message") (modal-p nil)
                         (close-caption "Dismiss") &allow-other-keys)
  "Create a message dialog window, transient for `owner' and with the
specified `title'. Set `modal-p' to t for a modal dialog. The close
button text is specified via `close-caption'.  Specifying `width' or
`height' will set the dimensions of the textview while enabling scroll
in the respective direction; omitting a size constraint will result in
the window sizing itself to accommodate the textview. Any unspecified
keyword arguments will be passed on to the textview."
  (with-objects
      (tv-args tv)
      ((win window :transient-for owner :modal-p modal-p :title title)
       (sbox scrollbox :parent win
                       :hscroll (when width :auto)
                       :vscroll (when height :auto))
       (cb button :parent win :text close-caption))

    (when width
      (grid-col-configure win 1 :min-size width))
    (when height
      (grid-row-configure win 1 :min-size height))
    (grid-col-configure win 1 :weight 1)
    (grid-row-configure win 1 :weight 1)
    (grid-pack win :columns 1 sbox cb)

    (setf tv-args (list 'textview :parent sbox))
    (loop for k in args by #'cddr
          for v in (cdr args) by #'cddr
          do (case k
               ((:width :height :title :modal-p :close-caption)
                'discard)
               (t
                (setf tv-args (append tv-args (list k v))))))
    (setf tv (apply #'make-instance tv-args))

    (with-registered-key win '(:escape) key
      (close-window win))
    (with-signal cb :clicked
      (close-window win))

    (show win)
    win))

(defstruct file-chooser-closed-event selected-path callback-data)

(defun file-chooser-dialog (owner title
                            &key (location (posix:getenv "HOME"))
                              (select-caption "Select") filters
                              freeform-entry callback-data)
  "Create a file chooser dialog window, transient for `owner' and with
the specified `title'. The file chooser's initial path may be given by
`location', an absolute namestring of a directory. This defaults to
the user's HOME directory. The text of the button concluding selection
and closing the dialog may be set via `select-caption' as appropriate.
`Filters' may be supplied as a list of pairs whose car is a
descriptive string (to be displayed in the filter dropdown) and cdr a
regex to be used with cl-ppcre to filter entries. The boolean argument
`freeform-entry', if set to T, enables a free-form filename input
entry plus a button to create a directory. This is useful for letting
the user specify a filename that does not yet exist.

The return value of this function is the newly created window object,
which can be used to track whether the window is already open (see the
utility macro `singleton-window'). When the dialog concludes, the
event `file-chooser-closed-event' is emitted on the owner, with
`selected-path' set to the absolute namestring of the selected file,
or nil if the user closed the dialog without making a selection. The
field `callback-data' is populated from the dialog argument; useful to
pass through a piece of application data."
  (with-objects
      ((path (namestring (cg.pathnames:pathname-as-directory location)))
       (show-hidden nil)
       (confirmed nil)
       (filter-list0 (append filters '(("All files (*)" . ".*"))))
       (filter-list (mapcar #'(lambda (f)
                                (cons (car f) (cl-ppcre:create-scanner (cdr f))))
                            filter-list0)))
      ((win window :transient-for owner :modal-p t :title title)
       (path-panel container :parent win)
       (path-label label :parent path-panel :text path)
       (up-btn button :parent path-panel :width 32 :height 32 :figure :arrow-up)
       (sb scrollbox :parent win :width 400 :height 300
                     :hscroll :auto :vscroll :auto)
       (lb listbox :parent sb :stripes t)
       (chk-show-hidden checkbutton :parent win :text "Show hidden entries")
       (filter-panel container :parent win)
       (filter-label label :parent filter-panel :text "Filter:")
       (filter-combo combobox :parent filter-panel
                              :editable nil :text (car (car filter-list))
                              :items filter-list)
       (entry-panel container :parent win)
       (entry entry :parent entry-panel)
       (mkdir button :parent entry-panel :text "+ Folder")
       (btn-panel container :parent win)
       (select button :parent btn-panel :text select-caption)
       (close button :parent btn-panel :text "Close"))

    (grid-col-configure path-panel 1 :weight 1 :margin 5)
    (grid-pack path-panel :columns 2 path-label up-btn)

    (grid-col-configure filter-panel 2 :weight 1)
    (grid-pack filter-panel :columns 2 (filter-label :pad-x 5) filter-combo)

    (when freeform-entry
      (grid-col-configure entry-panel 1 :weight 1)
      (grid-pack entry-panel :columns 2 entry (mkdir :margin-left 8 :pad-x 5)))

    (grid-col-configure btn-panel 1 :weight 1)
    (grid-attach select 1 2 :pad 3 :margin 5)
    (grid-attach close 1 3 :pad 3 :margin 5)

    (grid-col-configure win 1 :weight 1 :margin 8)
    (if freeform-entry
        (grid-pack win :columns 1
                   path-panel sb chk-show-hidden filter-panel entry-panel
                   btn-panel)
        (grid-pack win :columns 1
                   path-panel sb chk-show-hidden filter-panel btn-panel))
    (grid-row-configure win 2 :weight 1)

    (labels
        ((conclude ()
           (setf confirmed t)
           (close-window win))

         (set-path (p)
           (setf path p)
           (set-text entry "")
           (set-text path-label path)
           (populate-list-items))

         (populate-list-items ()
           (let* ((pathnames (cg.pathnames:list-directory path))
                  (items0 (mapcar #'base:pathname-get-last pathnames))
                  (items1 (if show-hidden
                              items0
                              (remove-if #'(lambda (s) (char= (char s 0) #\.)) items0)))
                  (scanner (cdr (get-selected-item filter-combo)))
                  (items (remove-if-not
                          #'(lambda (s)
                              (or (char= (char s (1- (length s))) #\/)
                                  (cl-ppcre:scan scanner s)))
                          items1)))
             (set-selected lb nil)
             (set-items lb (sort items #'string-lessp)))))

      (populate-list-items)

      (with-signal up-btn :clicked
        (emit win :goto-parent-dir))
      (with-registered-key win '(:control :up) key
        (emit win :goto-parent-dir))
      (with-signal win :goto-parent-dir
        (set-path (base:parent-dir (pathname path))))

      (with-signal chk-show-hidden :toggled
        (setf show-hidden (get-checked chk-show-hidden))
        (populate-list-items))

      (with-signal filter-combo :selection-changed
        (populate-list-items))

      (with-signal lb :selection-changed
        (let ((idx (get-selected lb)))
          (when idx
            (let ((item (nth idx (get-items lb))))
              (unless (base:directory-p item)
                (set-text entry item))))))

      (with-event (lb button-press-event (button double))
        (when (and (= button 1) double)
          (emit win :select-entry)))
      (with-registered-key win '(:return) key
        (emit win :select-entry))
      (with-signal win :select-entry
        (when (get-selected lb)
          (let* ((idx (get-selected lb))
                 (item (nth idx (get-items lb)))
                 (file (concatenate 'string path item)))
            (if (base:directory-p file)
                (set-path file)
                (conclude)))))

      (with-signal select :clicked
        (cond ((< 0 (length (get-text entry)))
               (let ((p (ignore-errors
                         (probe-file (concatenate 'string path (get-text entry))))))
                 (if (and p (base:directory-p p))
                     (set-path (namestring p))
                     (conclude))))
              ((get-selected lb)
               (if (base:directory-p (nth (get-selected lb) (get-items lb)))
                   (emit win :select-entry)
                   (conclude)))))

      (with-signal mkdir :clicked
        (when (< 0 (length (get-text entry)))
          (let* ((sp0 (concatenate 'string path (get-text entry)))
                 (sp (namestring (cg.pathnames:pathname-as-directory sp0))))
            (handler-case
                (progn
                  (ensure-directories-exist sp)
                  (set-path sp))
              (error (e)
                (format t "~A~%" e)
                (popup-choice-dialog win #x0000aa #xfff0b0
                                     (format nil "~A" e)
                                     "Dismiss" #'(lambda () )))))))

      (with-event (win close-event ())
        (let ((sp (when (and confirmed (< 0 (length (get-text entry))))
                    (concatenate 'string path (get-text entry)))))
          (emit owner (make-file-chooser-closed-event
                       :selected-path sp
                       :callback-data callback-data))))

      (with-signal close :clicked
        (close-window win))

      (with-registered-key win '(:escape) key
        (set-text entry "")
        (close-window win)))

    (show win)
    win))
