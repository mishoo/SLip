(in-package :sl-user)

(defun hash-additions (r)
  (let ((ch ((funcall r :read-char))))
    (case ch
      (#\$
       ''got-dollars?)
      (#\!
       `(not ,((funcall r :read-token))))
      (#\{
       (let ((list ((funcall r :read-list) #\} nil)))
         `(make-hash ,@list)))
      (#\[
       (let ((list ((funcall r :read-list) #\] nil)))
         `(vector ,@list)))
      (t
       ;; put it back and decline, so the standard reader can take over.
       ((funcall r :unread-char) ch)
       (values '#:irrelevant t)))))

(setf *read-table* (make-hash #\# #'hash-additions))

(format t "~S~%" #{:foo 1 #| comment
                           yeah |#
                   :bar 2
                   :baz ;; ignore
                   'the-baz})

(format t "~S~%" #[ #\a #\b
                   ;; comment
                   #\c pi ])
