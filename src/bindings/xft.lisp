;;;; This file is part of the Barium toolkit.
;;;; Copyright (C) 2025 Tom Szilagyi
;;;; SPDX-License-Identifier: MIT

(in-package #:barium.xft)

(define-foreign-library xft
  (:unix (:or "libXft.so.2" "libXft.so"))
  (t (:default "libXft")))
(use-foreign-library xft)

(define-foreign-library fontconfig
  (:unix (:or "libfontconfig.so.1" "libfontconfig.so"))
  (t (:default "libfontconfig")))
(use-foreign-library fontconfig)

(defcfun ("XftNameUnparse" %name-unparse) :bool
  (pattern :pointer)
  (string-return :pointer)
  (len :int))

(defcstruct xft-font-set
  (nfont :int)
  (sfont :int)
  (fonts :pointer))

(defcfun ("XftListFonts" %list-fonts) :pointer
  (dpy :pointer)
  (screen :int)
  &rest)

(defcfun ("FcFontSetDestroy" %font-set-destroy) :void
  (font-set :pointer))

(defun convert-key-value (kv)
  (let* ((sep (position #\= kv))
         (key (intern (string-upcase (subseq kv 0 sep)) :keyword))
         (value-str (subseq kv (1+ sep)))
         (value (case key
                  ((:index :slant :spacing) (parse-integer value-str))
                  ((:size :pixelsize :weight) (read-from-string value-str))
                  (t (string-trim " " value-str)))))
    (list key value)))

(defun convert-font-descr (fd)
  (let* ((toks (loop for start = 0 then (1+ finish)
                     for finish = (position #\: fd :start start)
                     collecting (subseq fd start finish)
                     until (null finish)))
         (family (car toks))
         (rest-toks (cdr toks)))
    (list family (mapcan #'convert-key-value rest-toks))))

(defun list-fonts (dpy screen)
  (let ((xfs (%list-fonts dpy screen
                          :pointer (null-pointer)
                          ;; FIXME constants from freetype:
                          :string "file" :string "index"
                          :string "foundry" :string "family"
                          :string "slant" :string "style"
                          :string "weight" :string "size"
                          :string "pixelsize" :string "encoding"
                          :string "spacing"
                          :pointer (null-pointer)))
        (result-list))
    (unwind-protect
         (with-foreign-slots ((nfont fonts) xfs (:struct xft-font-set))
           (loop for i from 0 below nfont do
             (let* ((pattern (mem-aref fonts :pointer i))
                    (result (with-foreign-pointer-as-string (m 4096)
                              (%name-unparse pattern m 4095))))
               (push (convert-font-descr result) result-list))))
      (%font-set-destroy xfs))
    (sort result-list #'string< :key #'car)))

(defun list-font-names (dpy screen)
  (labels
      ((split-on-comma (str)
         (loop for start = 0 then (1+ finish)
               for finish = (position #\, str :start start)
               collecting (subseq str start finish)
               until (null finish))))
    (let ((fonts (mapcar #'car (list-fonts dpy screen))))
      (remove-duplicates
       (sort (mapcan #'split-on-comma fonts) #'string<)
       :test #'string=))))
