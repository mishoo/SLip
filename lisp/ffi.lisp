(defpackage :sl-ffi
  (:use :sl :%)
  (:nicknames :ffi))

(in-package :sl-ffi)

(export '(defun-js lambda-js))

(defun to-js-name (name)
  (setf name (downcase (regexp-replace name #/-+/g "_")))
  (aif (regexp-exec name #/^%/)
       (setf name (strcat "_" (substr name 1))))
  (aif (regexp-exec name #/^\*(.*)\*$/)
       (setf name (upcase (svref it 1))))
  (aif (regexp-exec name #/^\+(.*)\+$/)
       (setf name (strcat "$" (upcase (svref it 1)))))
  name)

(defmacro defun-js (name args body)
  (let* ((parsed (%:parse-lambda-list args))
         (argnames (getf parsed :names))
         (js-name (to-js-name name))
         (js-argnames (mapcar #'to-js-name argnames)))
    `(defun ,name ,args
       (%js-apply ,(%js-eval (format nil "function ~A (~{~A~^, ~}) { ~A }"
                                     js-name js-argnames body))
                  (vector ,@argnames)))))

(defmacro lambda-js (args body)
  (let ((js-argnames (mapcar #'to-js-name args)))
    `(lambda args
       (%js-apply ,(%js-eval (format nil "function (~{~A~^, ~}) { ~A }"
                                     js-argnames body))
                  args))))
