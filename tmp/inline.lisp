(in-package :sl-user)

(setf %:*enable-inline* t)

(declaim (inline test-func))
(defun test-func (req1 req2 &optional (boo (compute-boo 5)) &key k1 &allow-other-keys))