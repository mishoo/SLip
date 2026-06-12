(defpackage :sl-ffi
  (:use :sl :%)
  (:nicknames :ffi)
  (:import-from :sl #:with-collectors))

(in-package :sl-ffi)

(export '(defun-js lambda-js defun-js/async lambda-js/async))

(defun to-js-name (name)
  (setf name (downcase (regexp-replace name #/-+/g "_")))
  (aif (regexp-exec name #/^%/)
       (setf name (strcat "_" (substr name 1))))
  (aif (regexp-exec name #/^\*(.*)\*$/)
       (setf name (upcase (svref it 1))))
  (aif (regexp-exec name #/^\+(.*)\+$/)
       (setf name (strcat "$" (upcase (svref it 1)))))
  name)

(defun lambda-list-args (lambda-list)
  ;; doing it this way instead of using (getf parsed :names) because
  ;; parse-lambda-list does not generate "passed-p" names; also, we need those
  ;; in reverse order since that's how they are stored in the env frame.
  (let ((parsed (%:parse-lambda-list lambda-list)))
    (with-collectors ((names add-name nconc-names))
      (nconc-names (getf parsed :required))
      (dolist (opt (getf parsed :optional))
        (add-name (or (caddr opt) (gensym "_")))
        (add-name (car opt)))
      (aif (getf parsed :rest)
           (add-name it))
      (dolist (key (getf parsed :key))
        (add-name (or (caddr key) (gensym "_")))
        (add-name (cadar key)))
      (dolist (aux (getf parsed :aux))
        (add-name (car aux)))
      names)))

(defmacro defun-js (name args body)
  (let* ((argnames (lambda-list-args args))
         (js-argnames (mapcar #'to-js-name argnames)))
    `(defun ,name ,args
       (%js-fwd ,(%js-eval (format nil "function (~{~A~^, ~}) { ~A }"
                                   js-argnames body))))))

(defmacro defun-js/async (name args body)
  (let* ((argnames (lambda-list-args args))
         (js-argnames (mapcar #'to-js-name argnames)))
    `(defun ,name ,args
       (%js-fwd ,(%js-eval (format nil "async function (~{~A~^, ~}) { ~A }"
                                   js-argnames body))))))

(defmacro lambda-js (args body)
  (let* ((argnames (lambda-list-args args))
         (js-argnames (mapcar #'to-js-name argnames)))
    `(lambda ,args
       (%js-fwd ,(%js-eval (format nil "function (~{~A~^, ~}) { ~A }"
                                   js-argnames body))))))

(defmacro lambda-js/async (args body)
  (let* ((argnames (lambda-list-args args))
         (js-argnames (mapcar #'to-js-name argnames)))
    `(lambda ,args
       (%js-fwd ,(%js-eval (format nil "async function (~{~A~^, ~}) { ~A }"
                                   js-argnames body))))))