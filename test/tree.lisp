(in-package #:barium-test)

(defun tree (&optional (host ""))
  (let* ((display (xlib:open-display host))
         (fw1 (find-window display #x3c00003))
         (fw2 (find-window display #x3a00002)))
    (when fw1
      (format t "0x~X: ~Ax~A at ~Ax~A border:~A~%"
              (window-id fw1)
              (drawable-width fw1) (drawable-height fw1)
              (drawable-x fw1) (drawable-y fw1)
              (drawable-border-width fw1)))
    (when fw2
      (format t "0x~X: ~Ax~A at ~Ax~A border:~A~%"
              (window-id fw2)
              (drawable-width fw2) (drawable-height fw2)
              (drawable-x fw2) (drawable-y fw2)
              (drawable-border-width fw2)))

    ;; NOTE: this does not work with separate top-level windows
    ;; already supervised by the WM
    ;(reparent-window fw2 fw1 300 300)

    (xlib:close-display display)))

(defun find-window-rec (display wid children)
  (if (null children)
      nil
      (or (find-window display wid (car children))
          (find-window-rec display wid (cdr children)))))

(defun find-window (display wid &optional root)
  (let* ((root-window (or root
                          (xlib:screen-root (first (xlib:display-roots display))))))
    (multiple-value-bind (children parent root)
        (query-tree root-window)
      (declare (ignorable parent root))
      (let ((fw (find-if #'(lambda (w) (eq (xlib:window-id w) wid)) children)))
        (when fw
          (return-from find-window fw)))
      (find-window-rec display wid children))))
