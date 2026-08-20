;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium-base)

;; Utility macros & functions

(defmacro instance-of (class instance)
  "Return T iff `instance' is a (direct or derived) instance of `class'"
  `(subtypep (type-of ,instance) ',class))

(defmacro reader-fn (var)
  `(lambda () ,var))

(defmacro with-objects (let-pairs obj-pairs &body body)
  `(let* (,@let-pairs
          ,@(loop for (var . (class . args)) in obj-pairs
                  collect `(,var (make-instance ',class ,@args))))
     ,@body))

(defmacro with-multi-accessors (entries &body body)
  (if entries
      (destructuring-bind (var accessor instance) (car entries)
        `(with-accessors (,(list var accessor)) ,instance
           (with-multi-accessors ,(cdr entries) ,@body)))
      `(progn ,@body)))

(defmacro clamp (minimum value maximum)
  "Clamp value to range between minimum and maximum"
  `(max ,minimum (min ,value ,maximum)))

(defun count-event (tab evt)
  (let ((cnt (or (gethash evt tab) 0)))
    (setf (gethash evt tab) (1+ cnt))))

(defun print-hash-table (tab &optional (stream t))
  (loop
    for k being the hash-keys in tab using (hash-value v)
    do (format stream "~&~A -> ~A~%" k v)))


;; String & list utilities

(defun strtok (str delim)
  (loop for start = 0 then (1+ finish)
        for finish = (position delim str :start start)
        collecting (subseq str start finish)
        until (null finish)))

(defun strjoin (tokens delim)
  (let ((fmt (format nil "~~{~~A~~^~A~~}" delim)))
    (format nil fmt tokens)))

(defun str-escape (str chars-to-escape &optional (esc-char #\\))
  "Return a copy of `str' with all occurrences of characters in the list
`chars-to-escape' preceded with `esc-char'."
  (with-output-to-string (out)
    (loop for ch across str
          do (if (member ch chars-to-escape)
                 (write-char esc-char out))
             (write-char ch out))))

(defun str-ends-with? (str substr)
  (let ((pos (search substr str :from-end t)))
    (and pos
         (= pos (- (length str) (length substr))))))

(defun remove-indices (list indices)
  "Return a copy of list with only those items whose zero-based indices
are not present in the list of indices."
  (loop for item in list
        for i = 0 then (1+ i)
        unless (member i indices) collect item))

(defun remove-nth (n list)
  (nconc (subseq list 0 n) (nthcdr (1+ n) list)))

(defun insert-nth (item n list)
  (nconc (subseq list 0 n) (cons item (nthcdr n list))))

(defun insert-after (list idx item)
  (push item (cdr (nthcdr idx list)))
  list)

(defun merge-plists (pl1 pl2)
  (let ((ret (copy-list pl1)))
    (loop for key in pl2 by #'cddr do
      (setf (getf ret key) (getf pl2 key)))
    ret))


;; Pathname utilities

(defun parent-dir (path)
  "Return the parent directory of `path', an absolute-path pathname,
in the same format. The parent of the root directory `/' is itself."
 (let ((pndir (reverse (pathname-directory path))))
   (namestring
    (if (equal pndir '(:absolute))
        (make-pathname :directory pndir)
        (make-pathname :directory (reverse (cdr pndir)))))))

(defun expand-dir (path)
  "Convert the pathname `path' to the equivalent absolute-path.
The input path may be one of several formats:
- an absolute path (starting with a slash);
- an absolute path anchored at a user's home (starting with ~username/);
- an absolute path anchored at the current user's home (starting with ~/);
- a relative path.
In all cases, the corresponding absolute-path pathname object is returned."
  (labels ((expand (dir rest)
             (concatenate
              'list
              (pathname-directory (cg.pathnames:pathname-as-directory dir))
              rest)))
    (let* ((pd (pathname-directory path))
           (dir (cond
                  ((null pd)
                   (expand (posix:getenv "PWD") nil))
                  ((eq :relative (car pd))
                   (expand (posix:getenv "PWD") (cdr pd)))
                  ((and (eq :absolute (car pd)) (eq :home (cadr pd)))
                   (expand (posix:getenv "HOME") (cddr pd)))
                  ((and (eq :absolute (car pd)) (consp (cadr pd))
                        (eq :home (caadr pd)))
                   (expand
                    ;; FIXME take this from /etc/passwd?
                    (pathname (format nil "/home/~A/" (cadadr pd)))
                    (cddr pd)))
                  ((eq :absolute (car pd))
                   ;; Do nothing - it's already an absolute path!
                   pd)
                  (t (error "Unrecognized path: ~S" path)))))
      (make-pathname :directory dir :defaults path))))

(defun directory-p (path)
  "Return T if path is a namestring corresponding to a directory."
  (equal (file-namestring path) ""))

(defun pathname-get-last (path)
  "Return the last component of a pathname object: either a filename
(a basename) or the last component of the path if it is a directory.
In the latter case, the directory name is followed by a trailing `/'."
  (if (directory-p path)
      (format nil "~A/" (car (last (pathname-directory path))))
      (file-namestring path)))

(defun xdg-config-home ()
  "Return the value of $XDG_CONFIG_HOME, or $HOME/.config if that is unset,
as a pathname object in directory form."
  (let ((home (posix:getenv "HOME"))
        (xc-home (posix:getenv "XDG_CONFIG_HOME")))
    (if xc-home
        (cg.pathnames:pathname-as-directory xc-home)
        (merge-pathnames
         (make-pathname :directory '(:relative ".config"))
         (cg.pathnames:pathname-as-directory home)))))
