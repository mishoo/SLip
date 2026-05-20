;;;; An implementation for the LOOP macro.
;;;;
;;;; (c) Mihai Bazon <mihai.bazon@gmail.com> 2025
;;;; License: MIT
;;;;
;;;; Minus eventual bugs, it lacks type declarations and parallel bindings
;;;; (WITH/AND, FOR/AND).
;;;;
;;;; Extensions:
;;;;   - FIND(ING) x MINIMIZING/MAXIMIZING form
;;;;   - STRCAT x (like COLLECT but produces a string)

(in-package :sl)

(export '(loop as in on by across named then else repeat when unless for do doing
          collect collecting append appending nconc nconcing sum summing maximize
          maximizing minimize minimizing with and into finally count counting from
          upfrom downfrom being each the of using hash-key hash-keys hash-value
          hash-values present-symbol present-symbols symbol symbols external-symbol
          external-symbols while until initially always never thereis to downto upto
          find maximizes minimizes that which below above strcat
          value loop-finish))

(defpackage :sl-loop
  (:use :sl)
  (:import-from :sl #:with-collectors))

(in-package :sl-loop)

(defparameter *clause-parsers* (make-hash-table))

(defparameter *loop-body* nil)
(defparameter *loop-variables* nil)
(defparameter *loop-start* nil)
(defparameter *loop-iterate* nil)
(defparameter *loop-finish* nil)
(defparameter *loop-return* nil)

(defparameter @loop-body nil)
(defparameter @loop-variables nil)
(defparameter @loop-start nil)
(defparameter @loop-iterate nil)
(defparameter @loop-finish nil)

(defparameter *loop-collect* nil)
(defparameter *loop-block-name* nil)

(defun parse-clause (args)
  (let ((sym (car args)))
    (unless (symbolp sym)
      (error "Expecting loop clause, got ~A" sym))
    (let ((parser (gethash (symbol-name sym) *clause-parsers*)))
      (unless parser
        (error "Unknown loop clause ~A" sym))
      (funcall parser (cdr args)))))

(defmacro list-add (ls thing)
  `(setf ,ls (setf (cdr ,ls) (cons ,thing nil))))

(defmacro list-nconc (ls elements)
  `(let (($els ,elements))
     (when $els
       (setf ,ls (last (setf (cdr ,ls) $els))))))

(defun register-parser (name parser)
  (cond
    ((null name))
    ((consp name)
     (register-parser (car name) parser)
     (register-parser (cdr name) parser))
    ((symbolp name)
     (register-parser (symbol-name name) parser))
    ((stringp name)
     (setf (gethash name *clause-parsers*) parser))))

(defmacro defparser (symbol args &body body)
  `(labels ((parser ,args ,@body))
     (register-parser ',symbol #'parser)))

(defun loop-variable-defined (name)
  (some (lambda (x)
          (if (consp x)
              (eq (car x) name)
              (eq x name)))
        (cdr @loop-variables)))

(defun dsetq (var data)
  (cond
    ((not var) (list data))
    ((symbolp var)
     (unless (loop-variable-defined var)
       (list-add *loop-variables* var))
     (when data
       (list `(setf ,var ,data))))
    ((consp var)
     (cond
       ((eq data '$data)
        `(,@(dsetq (car var) `(pop $data))
          ,@(dsetq (cdr var) '$data)))
       (data
        (list `(let (($data ,data))
                 ,@(dsetq (car var) `(pop $data))
                 ,@(dsetq (cdr var) '$data))))
       (t
        (dsetq (car var) nil)
        (dsetq (cdr var) nil))))))

(defun init-dsetq (var data)
  (cond
    ((consp var)
     (let ((vdata (gensym "data")))
       (list-add *loop-variables* (list vdata data))
       (let rec ((var var) (data vdata))
         (cond
           ((not var) nil)
           ((consp var)
            (rec (car var) `(pop ,vdata))
            (rec (cdr var) vdata))
           ((symbolp var)
            (list-add *loop-variables* (list var data)))))))
    ((symbolp var)
     (list-add *loop-variables* (list var data)))))

(defun iskw (x name)
  (if (and name (symbolp x))
      (if (listp name)
          (or (iskw x (car name))
              (iskw x (cdr name)))
          (string= (symbol-name x) (symbol-name name)))))

(defun parse-for-in (is-on var args)
  (let ((seq (gensym "list"))
        (next nil))
    (list-add *loop-variables* `(,seq ,(pop args)))
    (when (iskw (car args) 'by)
      (pop args)
      (setf next (gensym "next"))
      (list-add *loop-variables* `(,next ,(pop args))))
    (list-add *loop-body*
              `(unless ,(if is-on `(consp ,seq) seq)
                 (go $loop-end)))
    (let ((setvar (dsetq var (if is-on seq `(car ,seq)))))
      (list-nconc *loop-body* setvar))
    (list-add *loop-iterate*
              `(setf ,seq ,(if next
                               `(funcall ,next ,seq)
                               `(cdr ,seq)))))
  args)

(defun parse-for-across (var args)
  (let ((seq (gensym "array"))
        (index (gensym "index"))
        (length (gensym "length")))
    (list-nconc *loop-variables* `((,seq ,(pop args))
                                   (,index -1)
                                   (,length (length ,seq))))
    (list-add *loop-body* `(when (>= (incf ,index) ,length)
                             (go $loop-end)))
    (let ((setvar (dsetq var `(svref ,seq ,index))))
      (list-nconc *loop-body* setvar)))
  args)

(defun parse-for-equal (var args)
  (let ((init (dsetq var (pop args))))
    (cond
      ((iskw (car args) 'then)
       (pop args)
       (list-nconc *loop-start* init)
       (list-nconc *loop-iterate* (dsetq var (pop args))))
      (t
       (list-nconc *loop-body* init)))
    args))

(defun %check-positive-loop-step (step)
  (assert (> step 0) "LOOP FOR step must be positive")
  step)

(defun check-positive-loop-step (step)
  (cond
    ((numberp step)
     (%check-positive-loop-step step)
     step)
    (t
     `(%check-positive-loop-step ,step))))

(defun parse-for-arithmetic (var args)
  (unless var (setf var (gensym "WAT")))
  (let ((step nil))
    (let* ((init-form nil)
           (step-form nil)
           (limit-form nil)
           (limit)
           (step)
           (noteq nil)
           (kind (car args))
           (upwards t))

      (flet ((dig ()
               (cond
                 ((iskw (car args) '(from upfrom downfrom))
                  (when (iskw (car args) 'downfrom)
                    (setf upwards nil))
                  (when init-form
                    (error "LOOP for: more than one init form ~A" args))
                  (pop args)
                  (setf init-form (pop args))
                  (list-add *loop-variables* `(,var ,init-form))
                  t)

                 ((iskw (car args) '(to upto downto below above))
                  (when limit-form
                    (error "LOOP for: more than one limit form ~A" args))
                  (cond
                    ((iskw (car args) '(downto above))
                     (setf upwards nil)))
                  (setf noteq (iskw (pop args) '(below above))
                        limit-form (pop args))
                  (cond
                    ((numberp limit-form)
                     (setf limit limit-form))
                    (t
                     (setf limit (gensym "limit"))
                     (list-add *loop-variables* `(,limit ,limit-form))))
                  t)

                 ((iskw (car args) 'by)
                  (when step-form
                    (error "LOOP for: more than one step form ~A" args))
                  (pop args)
                  (setf step-form (pop args))
                  (cond
                    ((numberp step-form)
                     (setf step step-form))
                    (t
                     (setf step (gensym "step"))
                     (list-add *loop-variables*
                               `(,step ,(check-positive-loop-step step-form)))))
                  t))))
        (when (dig) (when (dig) (dig))))

      (unless init-form
        (if upwards
            (list-add *loop-variables* `(,var 0))
            (unless step-form
              (error "Downward LOOP requires init form"))))

      (when limit-form
        (let ((end-cond `(when (,(if noteq
                                     (if upwards '>= '<=)
                                     (if upwards '> '<)) ,var ,limit)
                           (go $loop-end))))
          (list-add *loop-body* end-cond)))

      (list-add *loop-iterate*
                `(setf ,var ,(if step-form
                                 `(,(if upwards '+ '-) ,var ,step)
                                 `(,(if upwards '1+ '1-) ,var))))))
  args)

(defun parse-for-being-symbols (var args)
  (let ((index (gensym "index"))
        (length (gensym "length"))
        (symbols (gensym "symbols"))
        (get-symbols nil)
        (next (pop args)))
    (cond
      ((iskw next '(present-symbol present-symbols))
       (setf get-symbols (list '%:%interned-symbols)))
      ((iskw next '(symbol symbols))
       (setf get-symbols (list '%:%accessible-symbols)))
      ((iskw next '(external-symbol external-symbols))
       (setf get-symbols (list '%:%external-symbols))))
    (setf next (pop args))
    (assert (iskw next '(in of)) "Bad LOOP for-being syntax: ~A" next)
    (push `(find-package ,(pop args)) get-symbols)
    (list-nconc *loop-variables* `((,index -1)
                                   (,symbols ,(nreverse get-symbols))
                                   (,length (length ,symbols))
                                   ,var))
    (list-nconc *loop-body* `((when (>= (incf ,index) ,length)
                                (go $loop-end))
                              (setf ,var (svref ,symbols ,index)))))
  args)

(defun parse-for-being (var args)
  (let ((next (pop args)))
    (assert (iskw next '(each the)) "Bad LOOP for-being syntax: ~A" next)
    (cond
      ((iskw (car args)
             '(present-symbol present-symbols
               symbol symbols
               external-symbol external-symbols))
       (parse-for-being-symbols var args))
      (t
       ;; hash table
       (macrolet ((dig-var ()
                    `(progn
                       (setf next (pop args))
                       (cond
                         ((iskw next '(hash-value hash-values))
                          (when vval
                            (error "LOOP for-being value variable already defined"))
                          (setf vval var))
                         ((iskw next '(hash-key hash-keys))
                          (when vkey
                            (error "LOOP for-being key variable already defined"))
                          (setf vkey var))
                         (t (error "Bad LOOP for-being syntax: ~A" next))))))
         (let ((iter (gensym "hash-iterator"))
               (itval (gensym "hash-current"))
               (hash-form nil)
               (vkey nil)
               (vval nil))
           (dig-var)
           (setf next (pop args))
           (assert (iskw next '(in of)) "Bad LOOP for-being syntax: ~A" next)
           (setf hash-form (pop args))
           (when (iskw (car args) 'using)
             (pop args)
             (let* ((args (pop args))
                    (var (cadr args)))
               (dig-var)))
           (list-add *loop-variables* `(,iter (hash-iterator ,hash-form)))
           (when vkey (list-add *loop-variables* vkey))
           (when vval (list-add *loop-variables* vval))
           (let ((next-item `(multiple-value-bind ($more $entry) (iterator-next ,iter)
                               (unless $more (go $loop-end))
                               ,@(when vkey
                                   `((setf ,vkey (svref $entry 0))))
                               ,@(when vval
                                   `((setf ,vval (svref $entry 1)))))))
             (list-add *loop-body* next-item))))
       args))))

(defparser (for as) (args)
  (let ((var (pop args))
        (kind (pop args)))
    (cond
      ((iskw kind '(in on))
       (parse-for-in (iskw kind 'on) var args))
      ((iskw kind '=)
       (parse-for-equal var args))
      ((iskw kind 'across)
       (parse-for-across var args))
      ((iskw kind '(from downfrom upfrom to upto below above by))
       (parse-for-arithmetic var (cons kind args)))
      ((iskw kind 'being)
       (parse-for-being var args))
      (t (error "Unknown token in LOOP FOR: ~A" kind)))))

(defparser repeat (args)
  (let ((count (gensym "repeat")))
    (list-add *loop-variables* `(,count ,(pop args)))
    (list-add *loop-body* `(when (< (decf ,count) 0)
                             (go $loop-end))))
  args)

(defparser return (args)
  (list-add *loop-body* `(return-from ,*loop-block-name* ,(pop args)))
  args)

(defparser named (args)
  (setf *loop-block-name* (car args))
  (cdr args))

(defparser (doing do) (args)
  (assert (consp (car args)) "LOOP: expecting compound form after DO")
  (let rec ((args args))
    (cond
      ((and args (consp (car args)))
       (list-add *loop-body* (car args))
       (rec (cdr args)))
      (t args))))

(defparser finally (args)
  (assert (consp (car args)) "LOOP: expecting compound form after FINALLY")
  (let rec ((args args))
    (cond
      ((and args (consp (car args)))
       (list-add *loop-finish* (car args))
       (rec (cdr args)))
      (t args))))

(defparser initially (args)
  (assert (consp (car args)) "LOOP: expecting compound form after INITIALLY")
  (let rec ((args args))
    (cond
      ((and args (consp (car args)))
       (list-add *loop-start* (car args))
       (rec (cdr args)))
      (t args))))

(defparser with (args)
  (let ((variable (pop args))
        (value (when (iskw (car args) '=)
                 (pop args)
                 (pop args))))
    (init-dsetq variable value)
    (cond
      ;; ((iskw (car args) 'and)
      ;;  ;; XXX: this is incorrect, AND should produce "parallel" bindings, but
      ;;  ;; it's kinda tricky to implement; I won't bother, at the moment, so
      ;;  ;; just recurse and compile it as WITH.
      ;;  (parser (cdr args)))
      (t
       args))))

(defmacro maybe-into (name &optional init)
  (let ((tmp (gensym)))
    `(let ((,tmp (cond
                   ((iskw (car args) 'into)
                    (progn (pop args) (pop args)))
                   (t
                    (setf *loop-return* ,name)))))
       (unless (loop-variable-defined ,tmp)
         (list-add *loop-variables* (list ,tmp ,init)))
       ,tmp)))

(defun make-list-collect-vars (args)
  (let ((name (if (iskw (car args) 'into)
                  (progn (pop args)
                         (pop args))
                  '$collect)))
    (aif (%:%assq name *loop-collect*)
         (list args name (cdr it))
         (let ((tail (gensym (%:strcat name "-TAIL"))))
           (when (eq name '$collect)
             (setf *loop-return* '$collect))
           (setf *loop-collect* (cons (cons name tail)
                                      *loop-collect*))
           (list args name tail)))))

(defparser (collect collecting) (args)
  (let* ((form (pop args))
         (vars (make-list-collect-vars args))
         (name (cadr vars)))
    (setf args (car vars))
    (list-add *loop-body* `(,name ,form)))
  args)

(defparser (append appending) (args)
  (let* ((form (pop args))
         (vars (make-list-collect-vars args))
         (name (cadr vars))
         (tail (caddr vars)))
    (setf args (car vars))
    (list-add *loop-body* `(,tail (copy-list ,form))))
  args)

(defparser (nconc nconcing) (args)
  (let* ((form (pop args))
         (vars (make-list-collect-vars args))
         (name (cadr vars))
         (tail (caddr vars)))
    (setf args (car vars))
    (list-add *loop-body* `(,tail ,form)))
  args)

(defparser (sum summing) (args)
  (let ((form (pop args))
        (name (maybe-into '$sum 0)))
    (list-add *loop-body* `(setf ,name (+ ,name ,form))))
  args)

(defparser (count counting) (args)
  (let ((form (pop args))
        (name (maybe-into '$count 0)))
    (list-add *loop-body* `(when ,form (incf ,name))))
  args)

(defparser strcat (args)
  (let ((form (pop args))
        (name (maybe-into '$strcat "")))
    (list-add *loop-body* `(setf ,name (%:strcat ,name ,form))))
  args)

(defun extremizing (name op args)
  (let ((form (pop args))
        (name (maybe-into name nil)))
    (list-add *loop-body* `(setf ,name (if ,name
                                           (,op ,name ,form)
                                           ,form))))
  args)

(defparser (maximize maximizing) (args)
  (extremizing '$max 'max args))

(defparser (minimize minimizing) (args)
  (extremizing '$min 'min args))

(defun maybe-more-clauses (args)
  (setf args (parse-clause args))
  (if (iskw (car args) 'and)
      (maybe-more-clauses (cdr args))
      args))

(defun parse-conditional (args negated)
  (let ((condition (pop args))
        (then-body (let* ((body (cons nil nil))
                          (*loop-body* body))
                     (setf args (maybe-more-clauses args))
                     (cdr body)))
        (else-body (when (iskw (car args) 'else)
                     (let* ((body (cons nil nil))
                            (*loop-body* body))
                       (setf args (maybe-more-clauses (cdr args)))
                       (cdr body)))))
    (let ((form `(if ,(if negated
                          `(not ,condition)
                          condition)
                     (progn ,@then-body)
                     (progn ,@else-body))))
      (list-add *loop-body* form)))
  args)

(defparser (if when) (args)
  (parse-conditional args nil))

(defparser unless (args)
  (parse-conditional args t))

(defparser while (args)
  (let ((condition (pop args)))
    (let ((form `(unless ,condition (go $loop-end))))
      (list-add *loop-body* form)))
  args)

(defparser until (args)
  (let ((condition (pop args)))
    (let ((form `(when ,condition (go $loop-end))))
      (list-add *loop-body* form)))
  args)

(defparser always (args)
  (let ((form `(unless ,(pop args)
                 (return-from ,*loop-block-name* nil))))
    (list-add *loop-body* form))
  (setf *loop-return* t)
  args)

(defparser never (args)
  (let ((form `(when ,(pop args)
                 (return-from ,*loop-block-name* nil))))
    (list-add *loop-body* form))
  (setf *loop-return* t)
  args)

(defparser thereis (args)
  (let ((form `(let (($obj ,(pop args)))
                 (when $obj
                   (return-from ,*loop-block-name* $obj)))))
    (list-add *loop-body* form))
  args)

;; Wish CL LOOP had something like this:
;;
;;   (loop for el in '(1 2 7 4) find el minimizing (/ 1 el))
;;
;;   (loop for el in '(1 2 7 4)
;;                  find the el which minimizes (/ 22 el) into best-el using (value best-val)
;;                  finally (return (list best-el best-val)))
;;
;; Let's just do it, it's simple:
(defparser find (args)
  (when (iskw (car args) 'the)
    (pop args))
  (let ((el (pop args))
        kind form name op)
    (when (iskw (car args) '(that which))
      (pop args))
    (setf kind (pop args))
    (case kind
      ((minimizing minimizes) (setf op '<))
      ((maximizing maximizes) (setf op '>))
      (t (error "Unsupported kind of FIND in LOOP: ~A" kind)))
    (setf form (pop args)
          name (maybe-into '$find-val))
    (let ((best (cond
                  ((iskw (car args) 'using)
                   (pop args)
                   (let ((x (pop args)))
                     (assert (and (consp x)
                                  (eq 'value (car x)))
                             "Expected (VALUE best-val)")
                     (cadr x)))
                  (t
                   (gensym "best")))))
      (list-nconc *loop-variables* (list best name))
      (list-add *loop-body* `(let (($val ,form))
                               (when (or (not ,best)
                                         (,op $val ,best))
                                 (setf ,best $val
                                       ,name ,el))))))
  args)

(defun expand-loop (args)
  (let ((@loop-body (cons nil nil))
        (@loop-variables (cons nil nil))
        (@loop-start (cons nil nil))
        (@loop-iterate (cons nil nil))
        (@loop-finish (cons nil nil))
        (*loop-return* nil)
        (*loop-block-name* nil)
        (*loop-collect* nil))
    (let ((*loop-body* @loop-body)
          (*loop-variables* @loop-variables)
          (*loop-start* @loop-start)
          (*loop-iterate* @loop-iterate)
          (*loop-finish* @loop-finish))
      (let rec ((args args))
        (when args
          (rec (parse-clause args)))))
    `(block ,*loop-block-name*
       (let* (,@(cdr @loop-variables))
         (with-collectors (,@(mapcar (lambda (cell)
                                       (list (car cell) (car cell) (cdr cell)))
                                     *loop-collect*))
           (macrolet ((loop-finish ()
                        `(go $loop-end)))
             (tagbody
              ,@(cdr @loop-start)
              $loop-next
              ,@(cdr @loop-body)
              ,@(cdr @loop-iterate)
                (go $loop-next)
              $loop-end))
           ,@(cdr @loop-finish)
           ,@(when *loop-return*
               `(,*loop-return*)))))))

(defmacro loop (&body args)
  (if (symbolp (car args))
      (expand-loop args)
      ;; simple loop
      `(block nil
         (tagbody
          $loop-next
          ,@args
            (go $loop-next)))))
