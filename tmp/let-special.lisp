(in-package :sl-user)

(defparameter *tmp* nil)

(defun foo ()
  (format t "*tmp* is ~A~%" *tmp*))

(let ((*tmp* 'assigned)
      (x (foo))))