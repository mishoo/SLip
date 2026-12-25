;;; this file contains helper functions that will be called from Ymacs
;;; to perform certain things, such as evaluating code or getting
;;; symbol completion.

(defpackage :ymacs
  (:use :sl :%))

(in-package :ymacs)

(import '(sl-ffi:defun-js))
(import '(sl::defun-memoize2))
(export '(make-dialog signal-info focus-editor))

(defglobal *handlers* (make-hash))

(defparameter *results* nil)

(defun-js send-ymacs-reply (req-id what value) "
  YMACS.callHooks('onLispResponse', req_id, what, value);
")

(defun-js %send-ymacs-notify (what value) "
  YMACS.callHooks('onLispNotify', what, value);
")

(defun-js make-dialog (width height) "
  return YMACS.makeDialog({ width, height, closable: true, draggable: true });
")

(defun-js signal-info (text &key is-html timeout anchor type) "
  YMACS.popupMessage({ text, isHtml: is_html, timeout, anchor, type });
")

(defun-js focus-editor () "
  YMACS.focus();
")

(defun send-ymacs-notify (what value)
  (%send-ymacs-notify (strcat what) value))

(defun ymacs-print-object-to-string (obj)
  (handler-case (print-object-to-string obj)
    (error (x)
      (%:console.dir obj x)
      (send-ymacs-notify :message ";; The following error occurred while printing object:")
      (send-ymacs-notify :error (print-object-to-string x))
      (send-ymacs-notify :message ";; Trying to print via %:%dump below. Also check devtools console.")
      (%:%dump obj))))

(defmacro define-handler (what (&rest args) &body body)
  (let ((name (intern (strcat "EXEC-" what)))
        (pass-args (gensym)))
    `(labels ((,name ,args ,@body))
       (setf (symbol-function ',name) #',name)
       (setf (gethash ,(symbol-name what) *handlers*)
             (lambda (req-id . ,pass-args)
               (sl-thread:make-thread
                (lambda ()
                  (%:%catch-all-errors)
                  (block out
                    (handler-bind
                        ((warning (lambda (x)
                                    (send-ymacs-notify :warning (ymacs-print-object-to-string x))))
                         (error (lambda (x)
                                  (send-ymacs-notify :error (ymacs-print-object-to-string x))
                                  (return-from out x))))
                      (let ((ret (apply #',name ,pass-args)))
                        (send-ymacs-reply req-id ,what ret)
                        ret))))
                :name "YMACS command"))))))

;; XXX: this should be obsoleted by the next handler.. remove.
(define-handler :read (pak str)
  (let ((*package* (or (and pak (ignore-errors (find-package pak)))
                       *package*)))
    (multiple-value-bind (token pos) (read-from-string str)
      (vector token pos))))

(define-handler :repl-read (code)
  (block out
    (let ((expr (handler-case (read-from-string code)
                  (end-of-file (c)
                    (return-from out
                      (vector nil (ymacs-print-object-to-string c))))
                  (reader-error (c)
                    (return-from out
                      (vector nil
                              (ymacs-print-object-to-string c)
                              (stream-error-line c)
                              (stream-error-column c)
                              (stream-error-position c)))))))
      (vector expr))))

(define-handler :eval (expr)
  (let ((ret (eval expr)))
    ret))

(define-handler :read-eval (pak str)
  (let ((*package* (or (and pak (ignore-errors (find-package pak)))
                       *package*)))
    (eval (read-from-string str))))

(defun save-result (val)
  (unless (eq val (car *results*))
    (push val *results*)
    (let ((cell (nthcdr 2 *results*)))
      (when cell (setf (cdr cell) nil)))))

(defun ymacs-print (&rest vals)
  (when vals (save-result (car vals)))
  (cond
    ((null vals)
     "; No value")
    ((cdr vals)
     (format nil "~{  ~A~^~%~}" vals))
    ((stringp (car vals))
     (car vals))
    (t
     (ymacs-print-object-to-string (car vals)))))

(define-handler :eval-print (expr)
  (multiple-value-call #'ymacs-print
                       (eval `(progn
                                (defglobal ,(intern "*") (car *results*))
                                (defglobal ,(intern "**") (cadr *results*))
                                (defglobal ,(intern "***") (caddr *results*))
                                ,expr))))

(define-handler :compile-file (filename)
  (let ((t1 (get-internal-run-time)))
    (prog1
        (load filename)
      (send-ymacs-notify :message
                         (strcat ";; " filename
                                 " compiled in "
                                 (number-fixed (/ (- (get-internal-run-time) t1) 1000) 3) " s")))))

(define-handler :eval-string (pak str &optional save)
  (let ((*package* (or (and pak (ignore-errors (find-package pak)))
                       *package*)))
    (let ((val (eval-string str)))
      (when save (save-result val))
      val)))

(define-handler :compile-string (code filename)
  (compile-string code filename))

(defun-memoize2 lev (a b)
  (cond
    ((zerop (length b))
     (length a))
    ((zerop (length a))
     (length b))
    ((eq (elt a 0) (elt b 0))
     (lev (substr a 1)
          (substr b 1)))
    (t
     (1+ (min (lev (substr a 1) b)
              (lev a (substr b 1))
              (lev (substr a 1)
                   (substr b 1)))))))

(labels ((symbol-completion (query all &optional pak)
           (let* ((rx (make-regexp (strcat "^"
                                           (regexp-replace
                                            (regexp-quote (regexp-replace query #/\./g "-"))
                                            #/[-_.\/]/g
                                            "[^-_./]*[-_./]"))
                                   "i"))
                  (matching (remove-if (lambda (name)
                                         (not (regexp-test name rx)))
                                       all
                                       :key #'symbol-name)))
             (mapcar
              #'string
              (sort matching
                    (lambda (a b)
                      (cond
                        ((and pak
                              (eq pak (symbol-package a))
                              (not (eq pak (symbol-package b))))
                         t)
                        ((and pak
                              (not (eq pak (symbol-package a)))
                              (eq pak (symbol-package b)))
                         nil)
                        (t
                         (< (lev (symbol-name a) query)
                            (lev (symbol-name b) query))))))))))

  (define-handler :list-symbol-completions (query)
    (let (m)
      (cond
        ;; keyword?
        ((setf m (regexp-exec query #/^:([^:]*)/))
         (let* ((query (elt m 1))
                (comps (ignore-errors
                        (symbol-completion query
                                           (as-list
                                            (%interned-symbols
                                             (find-package :keyword)))))))
           (mapcar (lambda (x) (strcat ":" x)) comps)))

        ;; fully qualified symbol?
        ((setf m (regexp-exec query #/^([^:]*?)(::?)([^:]*)/))
         (let* ((pak (ignore-errors
                      (find-package (upcase (elt m 1)))))
                (sep (elt m 2))
                (external (= 1 (length sep)))
                (query (elt m 3)))
           (when pak
             (mapcar (lambda (x) (strcat (package-local-name pak) sep x))
                     (symbol-completion query
                                        (as-list
                                         (%accessible-symbols pak external))
                                        pak)))))

        ;; no colon?
        ((regexp-test query #/[^:]/)
         (symbol-completion query
                            (append (mapcar (lambda (pak)
                                              (make-symbol (string (list pak ":"))))
                                            (list-all-packages))
                                    (as-list (%accessible-symbols *package* nil)))
                            *package*))

        ;; dunno what to do here, just return empty list
        (t
         nil)))))

(define-handler :list-packages ()
  (apply #'vector (sort (remove "%"
                                (mapcar #'package-name (list-all-packages))
                                :test #'string=)
                        #'string<)))

(define-handler :set-package (name)
  (let ((pak (ignore-errors (find-package name))))
    (unless pak (error "There's no package named ~S" name))
    (setf *package* (find-package name))))

(define-handler :macroexpand-1
    (package expstring &optional sl-mexp::*expand-compiler-macros*)
  (let* ((*package* (or (ignore-errors (find-package package))
                        *package*))
         (reader (%:lisp-reader expstring nil))
         (exp (cdr (funcall reader :toplevel))))
    (ymacs-print-object-to-string (macroexpand-1 exp))))

(define-handler :macroexpand-all
    (package expstring &optional sl-mexp::*expand-compiler-macros*)
  (let* ((*package* (or (ignore-errors (find-package package))
                        *package*))
         (reader (%:lisp-reader expstring nil))
         (exp (cdr (funcall reader :toplevel))))
    (ymacs-print-object-to-string (macroexpand-all exp))))

(defglobal *thread*
  (sl-thread:make-thread
   (lambda ()
     (let ((*package* (find-package :sl-user))
           (*readtable* *readtable*))
       (loop (handler-case (%receive *handlers*)
               (serious-condition (x)
                 (send-ymacs-notify :error "Error in main thread. This is probably bad.")
                 (send-ymacs-notify :error (ymacs-print-object-to-string x)))
               (warning (x)
                 (send-ymacs-notify :warning (ymacs-print-object-to-string x)))))))
   :name "YMACS main thread"))

(push :YMACS *features*)
