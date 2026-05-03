(defpackage :my
  (:use :sl :%))

(in-package :my)

(defun my-parse-lambda-list (args)
  (let ((all nil)
        (required nil)
        (optional nil)
        (rest nil)
        (key nil)
        (has-key nil)
        (aux nil)
        (allow-other-keys nil)
        (mode nil)
        (arg nil))
    (labels ((symp (x)
               (and x (not (eq x t)) (symbolp x)))

             (add (name)
               (unless (symp name)
                 (error/wp (strcat "Invalid name in lambda list " name)))
               (when (%memq name all)
                 (error/wp (strcat "Duplicate name in lambda list " name)))
               (push name all)
               name)

             (key-arg-names (arg)
               (cond
                 ((consp arg)
                  (add (cadr arg))
                  arg)
                 ((symp arg)
                  (list (intern (symbol-name arg) :keyword) (add arg)))
                 (t
                  (error/wp (strcat "Bad &key argument " arg))))))

      (tagbody
       $loop
         (cond
           ((null args)) ; done.

           ((symp args)
            (assert (and (not rest)
                         (or (null mode)
                             (eq mode '&optional)))
                    "Improper lambda list when &rest is not expected")
            (setq rest (add args))) ; and done.

           ((consp args)
            (case (setq arg (pop args))
              ((&optional)
               (assert (null mode)
                       "Bad &optional in lambda list")
               (setq mode '&optional))

              ((&rest &body)
               (assert (and (not rest)
                            (or (null mode)
                                (eq mode '&optional)))
                       "Bad &rest/&body in lambda list")
               (setq arg (pop args))
               (assert (symp arg)
                       (strcat "Invalid name for &rest argument: " arg))
               (setq rest (add arg)))

              ((&key)
               (assert (or (null mode)
                           (eq mode '&optional)
                           (eq mode '&rest))
                       "Bad &key in lambda list")
               (setq has-key t)
               (setq mode '&key))

              ((&allow-other-keys)
               (assert (eq mode '&key)
                       "Misplaced &allow-other-keys in lambda list")
               (setq mode '&allow-other-keys)
               (setq allow-other-keys t))

              ((&aux)
               (setq mode '&aux))

              (otherwise
               (case mode
                 ((nil)
                  (push (add arg) required))

                 ((&optional)
                  (cond
                    ((consp arg)
                     (push arg optional)
                     (add (car arg))
                     (when (caddr arg)
                       (add (caddr arg))))
                    ((symp arg)
                     (push (list (add arg)) optional))
                    (t
                     (error/wp (strcat "Bad &optional parameter: " arg)))))

                 ((&key)
                  (cond
                    ((consp arg)
                     (push (list* (key-arg-names (car arg)) (cdr arg)) key)
                     (when (caddr arg)
                       (add (caddr arg))))
                    ((symp arg)
                     (push (list (key-arg-names arg)) key))
                    (t
                     (error/wp (strcat "Bad &key parameter in lambda list: " arg)))))

                 ((&aux)
                  (cond
                    ((consp arg)
                     (add (car arg))
                     (push arg aux))
                    ((symp arg)
                     (push (list (add arg)) aux))
                    (t
                     (error/wp (strcat "Bad &aux parameter in lambda list: " arg)))))

                 ((&allow-other-keys)
                  (error/wp (strcat "Bad lambda list after &allow-other-keys: " arg))))))

            (go $loop))

           (t
            (error/wp (strcat "Bad lambda list: " args)))))

      (list :required (nreverse required)
            :optional (nreverse optional)
            :rest rest
            :key (nreverse key)
            :has-key has-key
            :aux (nreverse aux)
            :aok allow-other-keys
            :names (nreverse all)))))

(defun orig-parse-lambda-list (args)
  (let ((all nil)
        (required nil)
        (optional nil)
        (rest nil)
        (key nil)
        (has-key nil)
        (aux nil)
        (allow-other-keys nil))
    (labels
        ((symp (x)
           (and x (not (eq x t)) (symbolp x)))

         (add (name)
           (unless (symp name)
             (error/wp (strcat "Invalid name in lambda list " name)))
           (when (%memq name all)
             (error/wp (strcat "Duplicate name in lambda list " name)))
           (push name all)
           name)

         (rec (args)
           (cond
             ((null args))
             ((consp args)
              (case (car args)
                (&optional (rec-opt (cdr args)))
                ((&rest &body) (rec-rest (cdr args)))
                (&key (rec-key (cdr args)))
                (&aux (rec-aux (cdr args)))
                (otherwise
                 (assert (symp (car args)) "Symbol expected in lambda list")
                 (rec (cdr args))
                 (push (add (car args)) required))))
             ((symp args)
              (assert (not rest) "&rest already given")
              (setq rest (add args)))
             (t
              (error/wp "Bad lambda list"))))

         (rec-rest (args)
           (when (cdr args)
             (case (cadr args)
               (&key (rec-key (cddr args)))
               (&aux (rec-aux (cddr args)))
               (otherwise
                (error/wp "Bad lambda list after &rest"))))
           (setq rest (add (car args))))

         (rec-opt (args)
           (case (car args)
             ((&rest &body) (rec-rest (cdr args)))
             (&key (rec-key (cdr args)))
             (&aux (rec-aux (cdr args)))
             (otherwise
              (when (cdr args)
                (rec-opt (cdr args)))
              (cond
                ((consp (car args))
                 (push (car args) optional)
                 (when (caddar args)
                   (add (caddar args)))
                 (add (caar args)))
                ((symp (car args))
                 (push (list (add (car args))) optional))
                (t
                 (error/wp "Bad &optional parameter"))))))

         (key-arg-names (arg)
           (cond
             ((consp arg)
              (add (cadr arg))
              arg)
             ((symp arg)
              (list (intern (symbol-name arg) :keyword) (add arg)))
             (t
              (error/wp "Bad &key argument name"))))

         (rec-key (args)
           (setq has-key t)
           (case (car args)
             (&allow-other-keys
              (setq allow-other-keys t)
              (when (cdr args)
                (assert (eq '&aux (cadr args)) "Only &aux can follow in lambda list after &allow-other-keys")
                (rec-aux (cddr args))))
             (&aux (rec-aux (cdr args)))
             (otherwise
              (when (cdr args)
                (rec-key (cdr args)))
              (cond
                ((consp (car args))
                 (when (caddar args)
                   (add (caddar args)))
                 (push (list* (key-arg-names (caar args)) (cdar args)) key))
                ((symp (car args))
                 (push (list (key-arg-names (car args))) key))
                (args
                 (error/wp "Bad &key parameter in lambda list"))))))

         (rec-aux (args)
           (when (cdr args)
             (rec-aux (cdr args)))
           (cond
             ((consp (car args))
              (add (caar args))
              (push (car args) aux))
             ((symp (car args))
              (push (list (add (car args))) aux))
             (t
              (error/wp "Bad &aux parameter in lambda list")))))

      (rec args)
      (list :required required
            :optional optional
            :rest rest
            :key key
            :has-key has-key
            :aux aux
            :aok allow-other-keys
            :names all))))

(defun test1 (thunk)
  (let ((t1 (get-internal-run-time)))
    (funcall thunk)
    (- (get-internal-run-time) t1)))

(defun %test (thunk times)
  (assert (> times 1) "TEST: you gotta run it at least twice, man..")
  (loop for i from 1 to times
        for time = (test1 thunk)
        do (format t "Sample ~D: ~Dms~%" i time)
        when (> i 1) sum time into total
        and minimize time into min
        and maximize time into max
        finally (return (list min max (/ total (1- times))))))

(defmacro test (form &key (times 5))
  `(%test (lambda () ,form) ,times))