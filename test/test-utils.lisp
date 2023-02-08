(in-package #:barium-test)

(defun trace-evt (win evt params cb-data)
  (declare (ignore cb-data))
  (format t "~&evt on ~A:~%   ~A ~A~%" win evt params))

(defmacro bnd (widget event &body body)
  `(bind ,widget ,event
         #'(lambda (win evt params cb-data)
             (declare (ignorable win evt params cb-data))
             ,@body)))

(defmacro define-barium-test (name (&rest args) &body body)
  (let ((body-name (intern (format nil "~s-BODY" name))))
    `(progn
       (defun ,body-name (,@args)
         (macrolet ((exit-the-loop () nil))
           (let ((*exit-on-close-p* nil))
             ,@body)))
       (defun ,name (,@args)
         (macrolet ((exit-the-loop () `(exit-loop)))
           (with-barium ()
             ,@body
             (event-loop)))))))

(setf *print-circle* t)
