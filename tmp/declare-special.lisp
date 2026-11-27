(in-package :sl-user)

(defun foo ()
  (let ((qqq 5))
    (declare (special qqq))
    (bar)))

(defun bar ()
  (declare (special qqq))
  qqq)