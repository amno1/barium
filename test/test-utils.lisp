(in-package #:barium-test)

(defun trace-evt (win evt params cb-data)
  (declare (ignore cb-data))
  (format t "~&evt on ~A:~%   ~A ~A~%" win evt params))

(defmacro bnd (widget event &body body)
  `(bind ,widget ,event
         #'(lambda (win evt params cb-data)
             (declare (ignorable win evt params cb-data))
             ,@body)))

(defmacro define-barium-test (name &body body)
  (let ((body-name (intern (format nil "~s-BODY" name))))
    `(progn
       (defun ,body-name ()
         (macrolet ((exit-the-loop () nil))
           (let ((*exit-on-close-p* nil))
             ,@body)))
       (defun ,name ()
         (macrolet ((exit-the-loop () `(exit-loop)))
           (with-barium ()
             ,@body
             (event-loop :timeout 0.015)))))))

(setf *print-circle* t)
