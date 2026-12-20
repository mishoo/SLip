;;;; The following, unfortunately, no longer holds true:
;;;;
;;;; <lies>
;;;;     This file implements the compiler.  To bootstrap, it should be
;;;;     compiled using the JavaScript version (compiler.js).  That version
;;;;     will stall so to keep this working with compiler.js you should
;;;;     rely only on the following operators:
;;;;
;;;;     IF, QUOTE, PROGN, SETQ, NOT, C/C, LET, LET*, LABELS, FLET,
;;;;     LAMBDA, FUNCTION and %FN
;;;;
;;;;     Don't customize the reader in this file.
;;;; </lies>
;;;;
;;;; Yes, this file implements the compiler. But no, it can no longer be
;;;; compiled by compiler.js; it needs to be compiled by itself. As I kept
;;;; adding features, I ended up using them in the compiler itself — that's
;;;; easy: you compile it once, and then you can use the feature. This is why,
;;;; for example, I can use defun or defmacro before they are defined.
;;;;
;;;; Read “Trusting Trust” by Ken Thompson if you didn't already.
;;;;
;;;; At least, it should *only* use features defined here — so, no SETF, no
;;;; LOOP, no DO, no sequence functions, no FORMAT, etc. Maybe someday I will
;;;; bootstrap it once again, but for the time being, it has a life of its own.

(defmacro in-package (name)
  `(setq *package* (find-package ',name)))

(in-package :%)

(defmacro when (pred . body)
  `(if ,pred (progn ,@body)))

(defmacro unless (pred . body)
  `(if ,pred nil (progn ,@body)))

(defmacro cond clauses
  (when clauses
    (let ((first (car clauses)))
      (if (cdr first)
          (if (eq t (car first))
              `(progn ,@(cdr first))
              `(if ,(car first)
                   (progn ,@(cdr first))
                   (cond ,@(cdr clauses))))
          `(or ,(car first)
               (cond ,@(cdr clauses)))))))

;; props to http://norstrulde.org/ilge10/ - pasting here the original version,
;; because it's small and beautiful and it's the heart of quasiquotation:
;;
;; (set-symbol-function!
;;  'qq
;;  (labels ((qq (x)
;;             (if (consp x)
;;                 (if (eq 'qq-unquote (car x))
;;                     (cadr x)
;;                     (if (eq 'quasiquote (car x))
;;                         (qq (qq (cadr x)))
;;                         (if (consp (car x))
;;                             (if (eq 'qq-splice (caar x))
;;                                 (list 'append (cadar x) (qq (cdr x)))
;;                                 (list 'cons (qq (car x)) (qq (cdr x))))
;;                             (list 'cons (qq (car x)) (qq (cdr x))))))
;;                 (list 'quote x))))
;;    #'qq))
;;
;; The version below has a bunch of optimizations and uses `cond'.
(set-symbol-function!
 'qq
 (labels
     ((opt-splice (x)
        (cond
          ((cdr x)
           (let ((rest (qq (cdr x))))
             (if (if (consp rest) (eq 'append (car rest)))
                 (list* 'append (cadar x) (cdr rest))
                 (list 'append (cadar x) rest))))
          (t
           (cadar x))))
      (opt-list (first second rest)
        (cond
          ((not rest)
           (list 'list first second))
          ((not (consp rest))
           (list 'list* first second rest))
          ((eq 'list* (car rest))
           (list* 'list* first second (cdr rest)))
          ((eq 'list (car rest))
           (list* 'list first second (cdr rest)))
          (t
           (list 'list* first second rest))))
      (opt-cons (x)
        (let ((first (qq (car x)))
              (second (qq (cdr x))))
          (cond
            ((not second)
             (list 'list first))
            ((not (consp second))
             (list 'cons first second))
            ((eq 'list (car second))
             (list* 'list first (cdr second)))
            ((eq 'list* (car second))
             (list* 'list* first (cdr second)))
            ((eq 'cons (car second))
             (opt-list first (cadr second) (caddr second)))
            (t
             (list 'cons first second)))))
      (qq-vector (x)
        (let ((segments nil)
              (curr nil)
              (length (length x)))
          (let rec ((i 0))
            (cond
              ((< i length)
               (let ((el (svref x i)))
                 (cond
                   ((atom el)
                    (push el curr))
                   ((eq 'qq-unquote (car el))
                    (push (cadr el) curr))
                   ((eq 'qq-splice (car el))
                    (when curr
                      (push `(vector ,@(nreverse curr)) segments)
                      (setq curr nil))
                    (push `(apply #'vector ,(cadr el)) segments))
                   (t
                    (push (qq el) curr)))
                 (rec (1+ i))))
              ((and curr segments)
               `(vector-concat ,@(nreverse segments)
                               (vector ,@(nreverse curr))))
              (segments
               `(vector-concat ,@(nreverse segments)))
              (curr
               `(vector ,@(nreverse curr)))
              (t
               ;; well, we should never get here, but for completion...
               #())))))
      (qq (x)
        (cond
          ((or (numberp x)
               (stringp x)
               (regexpp x)
               (characterp x)
               (hash-table-p x))
           x)
          ((vectorp x)
           (qq-vector x))
          ((atom x)
           (if x (list 'quote x)))
          ((eq 'qq-unquote (car x))
           (cadr x))
          ((eq 'quasiquote (car x))
           (qq (qq (cadr x))))
          ((consp (car x))
           (if (eq 'qq-splice (caar x))
               (opt-splice x)
               (opt-cons x)))
          (t
           (opt-cons x)))))
   #'qq))

;; XXX: only for global functions for now, and it's risky if they use globals
;; which are not special (introduced with defconstant or defglobal).
(defparameter *enable-inline* nil)

(defun declaim-inline (names)
  (when *enable-inline*
    (foreach names
      (lambda (name)
        (multiple-value-bind (setter name) (%:maybe-setter name)
          (%set-symbol-prop (or setter name) :inline-request t))))))

(defmacro declaim (&rest declarations)
  (foreach declarations
    (lambda (decl)
      (case (car decl)
        ((inline) (declaim-inline (cdr decl)))))))

(defmacro defun (name args . body)
  (multiple-value-bind (setter name) (%:maybe-setter name)
    (let ((target (or setter name)))
      (check-not-locked target)
      (maybe-xref-info name (if setter 'setf 'defun))
      (let ((parsed-args (parse-lambda-list args))
            (fnid (list nil)))
        (if (%get-symbol-prop target :inline-request)
            (cond
              ((null-lexenv-p)
               (%set-symbol-prop target :inline t))
              (t
               (warn (strcat "Cannot inline function " target " (non-null lexenv)"))))
            (%set-symbol-prop target :inline nil))
        (%set-symbol-prop target :lambda-list parsed-args)
        (%set-symbol-prop target :lambda-body body)
        (%set-symbol-prop target :fnid fnid)
        `(progn
           ,@(when (%get-symbol-prop target :inline)
               `((%set-symbol-prop ',target :inline t)
                 (%set-symbol-prop ',target :lambda-list ',parsed-args)
                 (%set-symbol-prop ',target :lambda-body ',body)))
           (set-symbol-function! ',target
                                 (%fn-global ,fnid ,name ,args ,@body)))))))

(defun maybe-xref-info (name type)
  (when *xref-info*
    (%vector-push *xref-info*
                  (vector name type *current-pos*))))

(defmacro quasiquote (thing)
  (qq thing))

(defmacro defparameter (name val &optional documentation)
  (maybe-xref-info name 'defparameter)
  `(progn
     (%special! ',name)
     (setq ,name ,val)))

(defmacro defvar (name &optional (val nil val-passed-p) documentation)
  (maybe-xref-info name 'defvar)
  `(progn
     (%special! ',name)
     ,@(when val-passed-p
         `((unless (boundp ',name)
             (setq ,name ,val))))))

(defun warn-if-already-bound-constant (name)
  (when (and *constant-warnings*
             (%get-symbol-prop name :constant)
             (boundp name))
    (warn (strcat "Resetting constant: " name))))

(defmacro defconstant (name val &optional documentation)
  (maybe-xref-info name 'defconstant)
  `(progn
     (%global! ',name)
     (%set-symbol-prop ',name :constant t)
     (setq ,name ,val)))

(defmacro defglobal (name &optional (val nil val-passed-p))
  (maybe-xref-info name 'defglobal)
  `(progn
     (%global! ',name)
     ,@(when val-passed-p
         `((setq ,name ,val)))))

(defvar *package* nil)
(defvar *current-file* nil)
(defvar *current-pos* nil)
(defvar *url-prefix* nil)
(defvar *unknown-functions* nil)
(defvar *unknown-variables* nil)
(defvar *compiler-env* nil)
(defvar *xref-info* nil)
(defvar *load-timing* nil)
(defvar *delay-eval* nil)
(defvar *constant-warnings* nil)

(defvar *compiler-macros* (make-weak-hash))
(defvar *compiler-macro-val?* t)

(defvar *standard-output* (%make-text-memory-output-stream))
(defvar *error-output* (%make-text-memory-output-stream))
(defvar *trace-output* (%make-text-memory-output-stream))
(defvar *standard-input*)

(defparameter *sealed-packages* (make-weak-hash))

(defun check-not-locked (symbol)
  (when (and *sealed-packages*
             (or (symbol-function symbol)
                 (%macro symbol)))
    (let ((pak (symbol-package symbol)))
      (when (and (not (eq pak *package*))
                 (gethash pak *sealed-packages*))
        ;; by the time we'll have locks, we should have the full version of `error'.
        (error "Can't change global definition of ~S (package ~A is sealed)"
               symbol (package-name pak))))))

(defvar *build-count* 0)
(defmacro delay-eval body
  (if (zerop *build-count*)
      (setq *delay-eval* t))
  (list* 'progn body))

(defmacro and exps
  (cond
    ((cdr exps) `(if ,(car exps) (and ,@(cdr exps))))
    (exps (car exps))
    (t t)))

(defun maybe-setter (sym)
  (cond
    ((and (consp sym)
          (eq 'setf (car sym))
          (symbolp (cadr sym))
          (null (cddr sym)))
     (values (intern (strcat "(SETF " (cadr sym) ")")
                     (symbol-package (cadr sym)))
             (cadr sym)))
    (t
     (values nil sym))))

(defun error (msg)
  (%error msg))

(defun warn (msg)
  (%warn msg))

(defun error/wp (msg)
  (error (if *current-pos*
             (strcat msg " (" (or *current-file* "line") ":" *current-pos* ")")
             msg)))

(defmacro pop (name)
  (if (safe-atom-p name)
      `(%pop ,name)
      (error "POP: we don't have POP yet")))

(defmacro incf (var)
  `(setq ,var (1+ ,var)))

(defmacro decf (var)
  `(setq ,var (1- ,var)))

(defmacro push (obj place)
  `(setq ,place (cons ,obj ,place)))

(declaim (inline map1))
(defun map1 (func lst)
  (let ((ret '()))
    (tagbody
     :next
       (when lst
         (push (funcall func (pop lst)) ret)
         (go :next)))
    (nreverse ret)))

(declaim (inline map2))
(defun map2 (func lst1 lst2)
  (let ((ret '()))
    (tagbody
     :next
       (when (and lst1 lst2)
         (push (funcall func (pop lst1) (pop lst2)) ret)
         (go :next)))
    (nreverse ret)))

(declaim (inline map1-vector))
(defun map1-vector (func lst)
  (let ((ret (vector)))
    (tagbody
     :next
       (when lst
         (vector-push (funcall func (pop lst))
                      ret)
         (go :next)))
    ret))

(declaim (inline map2-vector))
(defun map2-vector (func lst1 lst2)
  (let ((ret (vector)))
    (tagbody
     :next
       (when (and lst1 lst2)
         (vector-push (funcall func (pop lst1) (pop lst2))
                      ret)
         (go :next)))
    ret))

(declaim (inline foreach))
(defun foreach (lst func)
  (tagbody
   :next
     (when lst
       (funcall func (pop lst))
       (go :next))))

(declaim (inline foreach/index))
(defun foreach/index (lst func)
  (let ((index -1))
    (tagbody
     :next
       (when lst
         (funcall func (pop lst) (incf index))
         (go :next)))))

(declaim (inline filter))
(defun filter (lst pred)
  (let ((ret nil))
    (tagbody
     :loop
       (when lst
         (when (funcall pred (car lst))
           (setq ret (cons (car lst) ret)))
         (setq lst (cdr lst))
         (go :loop)))
    (nreverse ret)))

(defmacro prog2 (exp1 exp2 . body)
  `(progn
     ,exp1
     (prog1 ,exp2 ,@body)))

(defun %ecase-error (expr cases)
  (error (strcat (%dump expr)
                 " fell through ECASE expression. Wanted: "
                 (%dump cases))))

(defun %case (expr cases errorp)
  (let* ((safe (safe-atom-p expr))
         (vexpr (if safe
                    expr
                    (gensym "CASE")))
         (exps nil)
         (code (let recur ((cases cases))
                 (cond
                   ((null cases)
                    (when errorp
                      `(%ecase-error ,vexpr ',(nreverse exps))))
                   ((consp (caar cases))
                    (cond
                      ((cdaar cases)
                       (when errorp
                         (foreach (caar cases)
                           (lambda (x)
                             (push x exps))))
                       `(if (%memq ,vexpr ',(caar cases))
                            (progn ,@(cdar cases))
                            ,(recur (cdr cases))))
                      (t
                       (when errorp
                         (push (caar cases) exps))
                       `(if (eql ,vexpr ',(caaar cases))
                            (progn ,@(cdar cases))
                            ,(recur (cdr cases))))))
                   ((and (not (cdr cases))
                         (%memq (caar cases) '(otherwise t)))
                    `(progn ,@(cdar cases)))
                   ((not (caar cases))
                    (recur (cdr cases)))
                   (t
                    (when errorp
                      (push (caar cases) exps))
                    `(if (eql ,vexpr ',(caar cases))
                         (progn ,@(cdar cases))
                         ,(recur (cdr cases))))))))
    (if safe
        code
        `(let ((,vexpr ,expr)) ,code))))

(defmacro case (expr . cases)
  (%case expr cases nil))

(defmacro ecase (expr . cases)
  (%case expr cases t))

(defmacro aif (cond . rest)
  `(let ((it ,cond))
     (if it ,@rest)))

(defconstant +keyword-package+ (find-package "KEYWORD"))

;;; BEGIN: reader

(defparameter *readtable*
  (make-hash :terminating '(#\( #\) #\❰ #\❱
                            #\# #\; #\` #\' #\" #\: #\,
                            #\SPACE #\NEWLINE #\RETURN #\TAB #\PAGE
                            #\NO-BREAK_SPACE
                            #\PARAGRAPH_SEPARATOR
                            #\LINE_SEPARATOR)))
(defvar *in-qq*)
(defvar *current-ref*)
(defparameter *read-suppress* nil)
(defvar *features* '(:slip))
(defmacro maybe-set-ref (&body body)
  `(let (($val (progn ,@body)))
     (when *current-ref*
       (ref-set *current-ref* $val)
       (setq *current-ref* nil))
     $val))
(defconstant +done-list+ (list '+done-list+))
(defconstant +dot-symbol+ (list '+dot-symbol+))
(defconstant +read-eof+ (list '+read-eof+))
(defvar *current-reader*)

(defun lisp-reader (input
                    &optional (eof +read-eof+)
                    &aux
                    (input (if (stringp input)
                               (%make-text-memory-input-stream input)
                               input))
                    references
                    toplevel-pos
                    argument
                    readtable
                    terminators)
  (labels
      ((peek ()
         (%stream-peek input))

       (next ()
         (%stream-next input))

       (unread (ch)
         (%stream-unread input ch))

       (save-pos ()
         (list (%stream-line input)
               (%stream-col input)))

       (print-pos (p)
         (strcat "line: " (car p) ", col: " (cadr p)))

       (read-while (pred)
         (let ((out "")
               (ch nil))
           (tagbody
            $next
              (when (and (setq ch (peek))
                         (funcall pred ch))
                (setq out (strcat out (next)))
                (go $next)))
           out))

       (read-integer ()
         (parse-integer (read-while #'digit-char-p)))

       (croak (&rest msg)
         (when *current-file*
           (setq *current-pos* (%stream-line input)))

         #-SLIP/CONDITIONS
         (error/wp (strcat msg
                           " (" (%stream-line input) ":" (%stream-col input) ")"))

         #+SLIP/CONDITIONS
         (error 'sl:reader-error
                :stream input
                :format-control "~{~A~} (~D:~D)"
                :format-arguments (list msg
                                        (%stream-line input)
                                        (%stream-col input))))

       (croak-eof (&rest msg)
         #-SLIP/CONDITIONS
         (apply #'croak msg)

         #+SLIP/CONDITIONS
         (error 'sl-stream::reader-end-of-file
                :stream input
                :format-control "~{~A~} (~D:~D)"
                :format-arguments (list msg
                                        (%stream-line input)
                                        (%stream-col input))))

       (skip-ws ()
         (let (ch)
           (tagbody
            $next
              (when (and (setq ch (peek))
                         (whitespacep ch))
                (next)
                (go $next)))))

       (read-escaped (end inces)
         (let ((out "")
               (ch nil)
               (escaped nil)
               (start (save-pos)))
           (tagbody
            $next
              (setq ch (next))
              (cond
                ((not ch)
                 (croak-eof "Unfinished string or regexp started on "
                            (print-pos start)))
                (escaped
                 (setq out (strcat out ch)
                       escaped nil)
                 (go $next))
                ((eq ch end)
                 (go $end))
                ((eq ch #\\)
                 (if inces (setq out (strcat out #\\)))
                 (setq escaped t)
                 (go $next))
                (t
                 (setq out (strcat out ch))
                 (go $next)))
            $end)
           out))

       (read-string ()
         (read-escaped #\" nil))

       (read-regexp ()
         (let ((str (read-escaped #\/ t))
               (mods (read-while
                      (lambda (ch)
                        (%memq (downcase ch) "dgimsuvy")))))
           (make-regexp str (downcase mods))))

       (skip-comment ()
         (tagbody
          $next
            (when (and (peek) (not (eql (next) #\Newline)))
              (go $next))))

       (skip-multiline-comment ()
         (let ((start (save-pos)))
           (tagbody
            $next
              (case (next)
                ((nil)
                 (croak-eof "Unfinished multiline comment started on "
                            (print-pos start)))
                (#\|
                 (cond
                   ((eql (peek) #\#)
                    (next))
                   (t (go $next))))
                (t
                 (go $next))))))

       (terminating-char-p (ch)
         (%memq ch terminators))

       (read-symbol-part (emb-exp)
         (let ((esc nil)
               (has-esc nil)
               (ch nil)
               (out ""))
           (tagbody
            $next
              (setq ch (next))
              (cond
                ((not ch)
                 (when esc
                   (croak-eof "Unfinished escaped symbol"))
                 (go $end))
                ((and (not esc)
                      (terminating-char-p ch))
                 (unread ch))
                ((eql ch #\\)
                 (unless (setq ch (next))
                   (croak-eof "EOF after backslash in symbol"))
                 (setq out (strcat out ch))
                 (go $next))
                ((eql ch #\|)
                 (cond
                   (emb-exp
                    (unread #\|)
                    (go $end))
                   (t
                    (setq has-esc t)
                    (setq esc (not esc))
                    (go $next))))
                (esc
                 (setq out (strcat out ch))
                 (go $next))
                (t
                 (setq out (strcat out (upcase ch)))
                 (go $next)))
            $end)
           (values out has-esc)))

       (read-symbol (emb-exp)
         (multiple-value-bind (part part-has-esc) (read-symbol-part emb-exp)
           (let (pak internal)
             (cond
               ((eq #\: (peek))
                (next)
                (when (eq #\: (peek))
                  (next)
                  (setq internal t))
                (multiple-value-bind (sym sym-has-esc) (read-symbol-part emb-exp)
                  (cond
                    (*read-suppress*
                     nil)
                    ((and (string= sym "")
                          (not sym-has-esc))
                     (croak "Empty symbol name or reader bug"))
                    ((string= part "")
                     (setq sym (intern sym #.+keyword-package+))
                     (export sym #.+keyword-package+)
                     sym)
                    (t
                     (setq pak (find-package part))
                     (cond
                       ((not pak)
                        (croak "Package " part " not found"))
                       (internal
                        (intern sym pak))
                       (t
                        (or (%find-exported-symbol sym pak)
                            (croak "Symbol " sym " not accessible in package " pak))))))))
               (*read-suppress* nil)
               ((string= part ".")
                +dot-symbol+)
               ((and (string= part "")
                     (not part-has-esc))
                (croak "Empty symbol name or reader bug"))
               (t
                (or (and (not part-has-esc)
                         (regexp-test part #/^[+-]?[0-9]*\.?[0-9]*$/)
                         (parse-number part))
                    (intern part *package*)))))))

       (char-constituent-p (ch)
         (and (regexp-test ch #/[a-z0-9_-]/i)
              (not (terminating-char-p ch))))

       (read-char ()
         (let ((name (strcat (next) (read-while #'char-constituent-p))))
           (or *read-suppress*
               (if (regexp-test name #/^U[0-9a-f]{4}$/i)
                   (code-char (parse-integer (substr name 1) 16))
                   (name-char name))
               (croak "Invalid character " name))))

       (feature-or (exps)
         (cond
           ((null exps) nil)
           ((null (cdr exps))
            (test-feature (car exps)))
           (t
            (or (test-feature (car exps))
                (feature-or (cdr exps))))))

       (feature-and (exps)
         (cond
           ((null exps) t)
           ((null (cdr exps))
            (test-feature (car exps)))
           (t
            (and (test-feature (car exps))
                 (feature-and (cdr exps))))))

       (test-feature (test)
         (cond
           ((atom test)
            (%memq test *features*))
           (t
            (case (car test)
              (:not
               (not (test-feature (cadr test))))
              (:or
               (feature-or (cdr test)))
              (:and
               (feature-and (cdr test)))
              (otherwise
               (croak "Unsupported feature test " (car test)))))))

       (read-sharp (emb-exp end-list allow-eof
                            &aux (ch (progn
                                       (unless argument
                                         (setq argument (read-integer)))
                                       (next))))
         (when argument
           (case ch
             ((#\= #\#))
             (otherwise
              (warn (strcat "A numeric argument was ignored in #" argument ch ".")))))
         (case ch
           (#\\ (read-char))
           (#\/ (read-regexp))
           (#\( (read-vector))
           (#\' (list 'function (read-token)))
           (#\: (make-symbol
                 (multiple-value-bind (name name-has-esc)
                     (read-symbol-part nil)
                   (cond
                     ((and (string= name "")
                           (not name-has-esc))
                      (croak "Empty symbol name or reader bug"))
                     (t
                      name)))))
           (#\.
            (let ((tok (read-token)))
              (unless *read-suppress*
                (multiple-value-prog1
                    (eval tok)
                  (setq readtable *readtable*
                        terminators (gethash :terminating readtable))))))
           (#\| (skip-multiline-comment) (read-token emb-exp end-list allow-eof))
           (#\+
            (cond (*read-suppress*
                   (read-token)
                   (read-token)
                   nil)
                  ((test-feature
                    (let ((*package* #.+keyword-package+))
                      (read-token)))
                   (read-token emb-exp end-list allow-eof))
                  (t
                   (let ((*read-suppress* t))
                     (read-token))
                   (read-token emb-exp end-list allow-eof))))
           (#\-
            (cond (*read-suppress*
                   (read-token)
                   (read-token)
                   nil)
                  ((not (test-feature
                         (let ((*package* #.+keyword-package+))
                           (read-token))))
                   (read-token emb-exp end-list allow-eof))
                  (t
                   (let ((*read-suppress* t))
                     (read-token))
                   (read-token emb-exp end-list allow-eof))))
           ((#\b #\B) (read-base2-number))
           ((#\o #\O) (read-base8-number))
           ((#\x #\X)
            (cond
              ((eq #\❰ (peek))
               (next)
               (read-string-template))
              (t
               (read-base16-number))))
           (#\=
            (unless argument
              (croak "Missing label for #="))
            (let ((*current-ref* argument))
              (maybe-set-ref (read-token))))
           (#\#
            (unless argument
              (croak "Missing label for ##"))
            (ref-get argument))
           (#\❰
            (read-string-template))
           ((#\j #\J #\c #\C)
            (cond
              ((eq #\❰ (peek))
               (next)
               (read-string-template))
              (t
               (croak "Bad syntax #" ch (peek)))))
           (otherwise (croak "Unsupported sharp syntax #" ch))))

       (ref-set (ref val)
         (%hash-set val ref references))

       (ref-get (ref)
         (multiple-value-bind (val found)
             (gethash ref references)
           (if found
               val
               (unless *read-suppress*
                 (croak "Reference to undefined label #" ref "#")))))

       (read-base2-number ()
         (let ((digits (read-symbol-part nil)))
           (if (regexp-test digits #/^[01]+$/)
               (parse-integer digits 2)
               (unless *read-suppress*
                 (croak "Bad base2 number: " digits)))))

       (read-base8-number ()
         (let ((digits (read-symbol-part nil)))
           (if (regexp-test digits #/^[0-7]+$/)
               (parse-integer digits 8)
               (unless *read-suppress*
                 (croak "Bad base8 number: " digits)))))

       (read-base16-number ()
         (let ((digits (read-symbol-part nil)))
           (if (regexp-test digits #/^[0-9a-f]+$/i)
               (parse-integer digits 16)
               (unless *read-suppress*
                 (croak "Bad hex number: " digits)))))

       (read-quote ()
         (let ((val (maybe-set-ref (list 'quote))))
           (%rplacd val (list (read-token)))
           val))

       (read-quasiquote ()
         (let* ((qq (list nil))
                (*in-qq* (cons qq *in-qq*))
                (val (maybe-set-ref (list nil))))
           (%rplacd val (list (read-token)))
           (if (car qq)
               (%rplaca val 'quasiquote)
               (%rplaca val 'quote))
           val))

       (read-comma ()
         (unless *in-qq* (croak "Comma outside quasiquote"))
         (skip-ws)
         (let ((qq (car *in-qq*))
               (*in-qq* (cdr *in-qq*)))
           (%rplaca qq t)
           (if (eq (peek) #\@)
               (progn (next)
                      (list 'qq-splice (read-token)))
               (list 'qq-unquote (read-token)))))

       (trim-end-spaces (str)
         (regexp-replace str #/[ ]+$/ ""))

       (read-string-template ()
         (let ((args '())
               (start (save-pos)))
           (macrolet
               ((add-segment (&optional trim)
                  `(let ((str (%get-output-stream-string segment)))
                     ,@(when trim
                         `((setq str (trim-end-spaces str))))
                     (unless (zerop (length str))
                       (push str args)))))
             (let rec ((ch (next))
                       (segment (%make-text-memory-output-stream)))
               (case ch
                 ((nil)
                  (croak "Unfinished string template started on " (print-pos start)))
                 (#\\
                  (cond
                    ((%:whitespacep (peek))
                     (skip-ws))
                    ((eq #\; (peek))
                     (add-segment t)
                     (skip-comment))
                    ((eq #\n (peek))
                     (next)
                     (%stream-put segment #\Newline))
                    ;;; XXX: perhaps add more escape characters?
                    (t
                     (%stream-put segment (next))))
                  (rec (next) segment))
                 (#\❰
                  (add-segment)
                  (push (read-embedded-exp) args)
                  (rec (next) segment))
                 (#\❱
                  (add-segment)
                  (setq args (nreverse args))
                  (cond
                    ((let rec ((args args))
                       (if args
                           (multiple-value-bind (constant? value)
                               (constant-value (car args))
                             (when constant?
                               (rec (cdr args))))
                           t))
                     (apply #'%:strcat (map1 #'eval args)))
                    (t
                     `(%:strcat ,@args))))
                 (otherwise
                  (%stream-put segment ch)
                  (rec (next) segment)))))))

       (read-embedded-exp ()
         (let ((exp (read-token t)))
           (skip-ws)
           (case (next)
             (#\|
              (read-embedded-filters exp))
             (#\❱
              exp)
             (otherwise
              (croak "Unfinished embedded ❰expression❱")))))

       (read-embedded-filters (exp)
         (let ((filter (read-token t)))
           (skip-ws)
           (cond
             ((consp filter)
              (setq exp `(,(car filter) ,exp ,@(cdr filter))))
             ((symbolp filter)
              (setq exp `(,filter ,exp)))
             (t
              (unless *read-suppress*
                (croak "Invalid filter" (%dump filter)))))
           (skip-ws)
           (let ((ch (next)))
             (case ch
               (#\❱
                exp)
               (#\|
                (read-embedded-filters exp))
               (otherwise
                (unread ch)
                (read-embedded-filters exp))))))

       (read-vector ()
         (let ((v (maybe-set-ref (vector)))
               (tok nil)
               (start (save-pos)))
           (tagbody
            $next
              (setq tok (read-token nil #\) t))
              (cond
                ((eq tok +read-eof+)
                 (croak-eof "Unfinished vector started on " (print-pos start)))
                ((eq tok +done-list+)
                 (go $end))
                ((eq tok +dot-symbol+)
                 (if *read-suppress*
                     (go $next)
                     (croak "Bad dot in constant vector")))
                (t
                 (vector-push tok v)
                 (go $next)))
            $end)
           v))

       (read-list (end-list allow-dot)
         (let* ((ret (list nil))
                (p ret)
                (tok nil)
                (start (save-pos)))
           ;; just in case the list immediately references itself (kinda
           ;; pointless), unroll one iteration so we call maybe-set-ref on the
           ;; first cell only.
           (tagbody
              (setq tok (maybe-set-ref (list nil)))
              (%rplaca tok (read-token nil end-list t))
              (cond
                ((eq (car tok) +read-eof+)
                 (croak-eof "Unfinished list started on " (print-pos start)))
                ((eq (car tok) +done-list+)
                 (go $end))
                ((eq (car tok) +dot-symbol+)
                 (croak "Dot cannot start a list"))
                (t
                 (setq p (%rplacd p tok))))
            $next
              (setq tok (read-token nil end-list t))
              (cond
                ((eq tok +read-eof+)
                 (croak-eof "Unfinished list started on " (print-pos start)))
                ((eq tok +done-list+)
                 (go $end))
                ((eq tok +dot-symbol+)
                 (unless allow-dot
                   (croak "Dotted list not allowed here"))
                 (%rplacd p (read-token))
                 (unless (eq +done-list+ (read-token nil end-list))
                   (croak "Bad dotted list"))
                 (go $end))
                (t
                 (setq p (%rplacd p (list tok)))
                 (go $next)))
            $end)
           (cdr ret)))

       (set-toplevel-pos ()
         (unless (or toplevel-pos *read-suppress*)
           (setq toplevel-pos (%stream-line input))))

       (internal-read-token (ch emb-exp end-list allow-eof)
         (case ch
           (#\; (skip-comment) (read-token emb-exp end-list allow-eof))
           (#\" (read-string))
           (#\( (set-toplevel-pos) (read-list #\) t))
           (#\# (read-sharp emb-exp end-list allow-eof))
           (#\` (read-quasiquote))
           (#\, (read-comma))
           (#\' (read-quote))
           (otherwise
            (unread ch)
            (let ((sym (read-symbol emb-exp)))
              (when (and (eq +dot-symbol+ sym)
                         (not end-list))
                (unless *read-suppress*
                  (croak "Unexpected DOT.")))
              sym))))

       (set-argument (value)
         (setq argument value))

       (read-token (&optional emb-exp end-list allow-eof)
         (skip-ws)
         (let ((ch (next))
               (reader nil))
           (setq argument nil)
           (cond
             ((not ch) (if allow-eof +read-eof+ (croak-eof "Unexpected EOF.")))
             ((setq reader (gethash ch readtable))
              (let ((val (multiple-value-list (funcall reader #'the-reader))))
                (cond
                  ((null val) ;; skip token
                   (read-token emb-exp end-list allow-eof))
                  (t (let ((token (car val))
                           (decline (cadr val)))
                       (if decline ;; retry with internal reader
                           (internal-read-token ch emb-exp end-list allow-eof)
                           token))))))
             ((eq ch end-list)
              +done-list+)
             (t
              (internal-read-token ch emb-exp end-list allow-eof)))))

       (read-toplevel (&optional end-list)
         (setq references (make-hash)
               toplevel-pos nil
               readtable *readtable*
               terminators (gethash :terminating readtable))
         (let* ((*current-reader* #'the-reader)
                (*in-qq* nil)
                (*current-ref* nil)
                (tok (read-token nil end-list t)))
           (cons toplevel-pos (if *read-suppress*
                                  nil
                                  (if (eq tok +read-eof+)
                                      eof
                                      tok)))))

       (the-reader (what)
         (ecase what
           (:toplevel (read-toplevel))
           (:pos (%stream-pos input))
           (:col (%stream-col input))
           (:line (%stream-line input))
           (:stream input)
           (:eof-value eof)
           (:save-pos #'save-pos)
           (:print-pos #'print-pos)
           (:read-char #'next)
           (:peek-char #'peek)
           (:unread-char #'unread)
           (:skip-whitespace #'skip-ws)
           (:read-integer #'read-integer)
           (:read-list #'read-list)
           (:read-token #'read-token)
           (:read-toplevel #'read-toplevel)
           (:set-argument #'set-argument))))

    #'the-reader))

;;; END: reader

;;; compiler...

(defmacro with-seq-output (out . body)
  (let ((seq (gensym)))
    `(let ((,seq (vector)))
       (macrolet ((,out args
                    `(%seq-cat ,',seq (list ,@args))))
         ,@body)
       ,seq)))

(defmacro return (&optional val)
  `(return-from nil ,val))

(declaim (inline lambda-keyword-p))
(defun lambda-keyword-p (sym)
  (%memq sym #(&optional &rest &body &key &aux &allow-other-keys)))

(declaim (inline macro-keyword-p))
(defun macro-keyword-p (sym)
  (%memq sym #(&whole &environment)))

(defun ordinary-lambda-list-p (args)
  (let dig ((args args)
            (seen nil))
    (cond
      ((symbolp args))
      ((atom args)
       (error/wp "Bad macro lambda list"))
      ((listp (car args))
       (when (and seen (symbolp (caar args)))
         (dig (cdr args) t)))
      ((%memq (car args) #(&rest &body))
       (when (symbolp (cadr args))
         (dig (cddr args) seen)))
      ((lambda-keyword-p (car args))
       (dig (cdr args) t))
      ((macro-keyword-p (car args))
       nil)
      (t
       (dig (cdr args) seen)))))

(defmacro assert (p msg)
  `(or ,p (error/wp ,msg)))

(defun parse-lambda-list (args)
  (let ((all nil)
        (aux-all nil)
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

         (add (name &optional is-aux)
           (unless (symp name)
             (error/wp (strcat "Invalid name in lambda list " name)))
           (cond
             (is-aux
              (push name aux-all))
             (t
              (when (%memq name all)
                (error/wp (strcat "Duplicate name in lambda list " name)))
              (push name all)))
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
              (add (caar args) t)
              (push (car args) aux))
             ((symp (car args))
              (push (list (add (car args) t)) aux))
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
            :names (nconc all aux-all)))))

;; INLINE-CALL takes a parsed lambda list (as returned by PARSE-LAMBDA-LIST
;; above), a list of VALUES to bind arguments to (forms), and a BODY, and
;; returns a LET form that executes BODY, as if executed by a function with
;; the given lambda list when called with VALUES. It returns 'DECLINE to
;; refuse inlining when the call site (VALUES) includes non-constant argument
;; names.
;;
;; XXX: disabled, for now (see declaim-inline earlier). It isn't sound, since
;; free variables in body might become clobbered by the current lexical
;; environment. Can't do proper analysis here, we'd have to call this after
;; the body has been transformed to some IR (to be defined) which clearly
;; marks references to local vs. free variables.
(defun inline-call (fname values &optional
                          (lambda-list nil lambda-list-passed-p)
                          (body nil body-passed-p))
  (when fname
    (unless lambda-list-passed-p
      (setq lambda-list (%get-symbol-prop fname :lambda-list)))
    (unless body-passed-p
      (setq body (%get-symbol-prop fname :lambda-body))))

  (let ((required (getf lambda-list :required))
        (optional (getf lambda-list :optional))
        (rest (getf lambda-list :rest))
        (key (getf lambda-list :key))
        (aok (getf lambda-list :aok))
        (aux (getf lambda-list :aux))
        (parallel nil)
        (sequential nil)
        (resolved nil)
        (call-aok nil))

    (labels ((find-key-arg (argname)
               (let rec ((key key))
                 (when key
                   (if (eq argname (caaar key))
                       (car key)
                       (rec (cdr key))))))

             (find-key-value (argname)
               (let rec ((v values))
                 (when v
                   (if (eq argname (car v))
                       (cadr v)
                       (rec (cddr v))))))

             (want-constant (argname)
               (multiple-value-bind (const? value) (constant-value argname)
                 (unless const?
                   (return-from inline-call 'decline))
                 value)))

      (foreach required
        (lambda (varname)
          (unless values
            (error/wp (strcat "Missing required argument " varname)))
          (push (list varname (pop values)) parallel)))

      (foreach optional
        (lambda (argdef)
          (destructuring-bind (varname &optional default suppname) argdef
            (cond
              ((null values)
               (multiple-value-bind (const? value) (constant-value default)
                 (if const?
                     (push (list varname value) parallel)
                     (push (list varname default) sequential)))
               (when suppname
                 (push (list suppname nil) parallel)))
              (t
               (push (list varname (pop values)) parallel)
               (when suppname
                 (push (list suppname t) parallel)))))))

      (when rest
        (cond
          (sequential
           ;; if we already have stuff in `sequential', that means there are
           ;; no more values. `rest' goes there as well, because earlier
           ;; bindings in `sequential' must not see it.
           (push (list rest nil) sequential))
          (t
           (push (list rest `(list ,@values)) parallel))))

      (when key
        (unless (evenp (length values))
          (error/wp "INLINE-CALL: odd number of &key arguments"))

        (setq call-aok (want-constant (find-key-value :allow-other-keys)))

        (let rec ((v values)
                  (index 1))
          (when v
            (let* ((argname (want-constant (car v)))
                   (argval (cadr v))
                   (keyarg (find-key-arg argname)))
              (cond
                (keyarg
                 ;; known argument. The internal name is in CADAR.
                 (cond
                   (rest
                    (push (list (cadar keyarg) `(nth ,index ,rest))
                          sequential))
                   (t
                    (let ((temp (gensym (caar keyarg))))
                      (push (list temp argval) parallel)
                      (push (list (cadar keyarg) temp)
                            sequential))))
                 (when (caddr keyarg) ;; supplied-p, define as T
                   (push (list (caddr keyarg) t) sequential))
                 (push (cadar keyarg) resolved)
                 (rec (cddr v) (+ index 2)))

                ((or aok call-aok)
                 (unless (or rest (%:safe-atom-p argval))
                   ;; should eval for side-effects, invent a name for it
                   (let ((temp (gensym "EVAL")))
                     (push (list temp argval) parallel)))
                 (rec (cddr v) (+ index 2)))

                (t
                 ;; seems in order to croak here if the argname
                 ;; isn't known and we don't have AOK.
                 (error/wp (strcat "INLINE-CALL: unknown keyword argument " argname)))))))

        ;; default values and supplied-p NIL for unsupplied key arguments
        (let ((remaining
               (filter key (lambda (keyarg)
                             (not (%memq (cadar keyarg) resolved))))))
          (foreach remaining
            (lambda (keyarg)
              (push (list (cadar keyarg) (cadr keyarg))
                    sequential)
              (when (caddr keyarg) ;; supplied-p, define as NIL
                (push (list (caddr keyarg) nil)
                      sequential))))))

      ;; &AUX list is cute too, just dump them all to SEQUENTIAL.
      (foreach aux
        (lambda (argdef)
          (destructuring-bind (varname &optional value) argdef
            (push (list varname value) sequential))))

      `(let ,(nreverse parallel)
         (let* ,(nreverse sequential)
           (block ,fname
             (let ()
               ;; XXX: declarations won't work.
               ,@body)))))))

;;;; This has been implemented as primitive (%:%find-in-env) because it's called
;;;; a lot during compilation and it's embarrasingly slow.
;;
;; (defun find-in-compiler-env (name type env)
;;   (labels ((position (v i j)
;;              (tagbody
;;               next
;;               (when (< j 0)
;;                 (return-from position nil))
;;               (let ((x (svref v j)))
;;                 (if (and (eq name (car x))
;;                          (eq type (cadr x)))
;;                     (return-from position
;;                       (list* i j (cddr x)))))
;;               (decf j)
;;               (go next)))
;;            (frame (env i)
;;              (when env
;;                (let* ((v (car env))
;;                       (skip (and (consp v)
;;                                  (eq '%skip-count (car v))
;;                                  (pop v))))
;;                  (or (position v i (1- (length v)))
;;                      (frame (cdr env) (if skip i (1+ i))))))))
;;     (frame env 0)))

(defun null-lexenv-p (&optional (env *compiler-env*))
  (not (and env (gethash :lex env))))

(defun find-in-compiler-env (name type env)
  (%:%find-in-env name type env))

(defun find-macrolet-in-compiler-env (name &optional (env *compiler-env*))
  (when env
    (aif (find-in-compiler-env name :func (gethash :lex env))
         (getf (cddr it) :macro))))

(defun find-symbol-macrolet-in-compiler-env (name &optional (env *compiler-env*))
  (and env (symbolp name)
       (aif (find-var-in-compiler-env name)
            (getf (cddr it) :smac))))

(defun find-var-in-compiler-env (name &optional (env *compiler-env*))
  (when env
    (find-in-compiler-env name :var (gethash :lex env))))

(defun safe-atom-p (thing &optional (env *compiler-env*))
  "Tells us if we can safely evaluate THING multiple times during macro
   expansion. That is, if THING is a constant, or a symbol which is not bound
   via SYMBOL-MACROLET in the current compiler environment."
  (and (atom thing)
       (not (and (symbolp thing)
                 (aif (find-var-in-compiler-env thing)
                      (eq :smac (caddr it)))))))

(defun %dbind-error-missing-arg (arg)
  (error (strcat "DESTRUCTURING-BIND: Missing required argument: " arg)))

(defun %dbind-error-missing-sublist ()
  (error/wp "DESTRUCTURING-BIND: Missing sublist"))

(defun %fn-destruct (macro? args values body &key default-value)
  (let (names decls)
    (let ((topv (gensym))
          (whole nil)
          (env nil))
      (labels
          ((whole ()
             (or whole (setq whole (gensym))))
           (add (name val)
             (cond
               ((symbolp name)
                (push `(,name ,val) decls))
               ((consp name)
                (let ((current (gensym "dstr")))
                  (add current val)
                  (rec nil nil nil nil name current 0)))
               (t
                (error/wp (strcat "Unknown destructuring pattern: " name)))))
           (rec (optional? rest? key? aux? args values i)
             (when args
               (cond
                 ((symbolp args)
                  (add args values))
                 ((consp args)
                  (let ((thisarg (car args)))
                    (cond
                      ((symbolp thisarg)
                       (case thisarg
                         (&whole
                          (when (plusp i) (error/wp "Misplaced &WHOLE"))
                          (let ((thisarg (cadr args)))
                            (unless thisarg
                              (error/wp "Missing variable name for &WHOLE"))
                            (add thisarg (if (and macro? (eq topv values))
                                             (whole) values)))
                          (rec nil nil nil nil (cddr args) values i))

                         (&environment
                          (unless macro?
                            (error/wp "&environment can only appear in macro lambda lists"))
                          (when env
                            (error/wp "&environment seen more than once"))
                          (setq env (cadr args))
                          (rec nil nil nil nil (cddr args) values i))

                         (&optional
                          (when (or optional? rest? key? aux?)
                            (error/wp "Invalid &OPTIONAL"))
                          (rec t nil nil nil (cdr args) values i))

                         ((&rest &body)
                          (when (or rest? key? aux?)
                            (error/wp "Invalid &REST/&BODY"))
                          (let ((thisarg (cadr args)))
                            (unless thisarg
                              (error/wp "Missing variable name for &REST"))
                            (add thisarg values))
                          (rec nil t nil nil (cddr args) values i))

                         (&key
                          (when (or key? aux?)
                            (error/wp "Invalid &KEY"))
                          (rec nil nil t nil (cdr args) values i))

                         (&aux
                          (when aux?
                            (error/wp "Invalid &AUX"))
                          (rec nil nil nil t (cdr args) values i))

                         (t
                          (when (%memq thisarg names)
                            (error/wp (strcat "Argument seen twice: " thisarg)))
                          (push thisarg names)
                          (cond
                            (optional?
                             (add thisarg (if default-value
                                              `(or (pop ,values) ,default-value)
                                              `(pop ,values))))
                            (aux?
                             (add thisarg nil))
                            (key?
                             (add thisarg (if default-value
                                              `(getf ,values ,(intern (symbol-name thisarg)
                                                                      #.+keyword-package+)
                                                     ,default-value)
                                              `(getf ,values ,(intern (symbol-name thisarg)
                                                                      #.+keyword-package+)))))
                            (t
                             (add thisarg `(if ,values
                                               (pop ,values)
                                               (%dbind-error-missing-arg ',thisarg)))))
                          (rec optional? rest? key? aux? (cdr args) values (1+ i)))))

                      ((consp thisarg)
                       (cond
                         (optional?
                          (let ((thisarg (car thisarg))
                                (default (if (cdr thisarg)
                                             (cadr thisarg)
                                             default-value))
                                (thisarg-p (caddr thisarg)))
                            (when thisarg-p
                              (add thisarg-p `(if ,values t nil)))
                            (add thisarg `(if ,values (pop ,values) ,default))))
                         (key?
                          (let ((thisarg (car thisarg))
                                (default (if (cdr thisarg)
                                             (cadr thisarg)
                                             default-value))
                                (thisarg-p (caddr thisarg)))
                            (when thisarg-p
                              (add thisarg-p nil))
                            (let* ((val (gensym))
                                   (setdef `(if (eq ,val '%not-found)
                                                ,default
                                                (progn
                                                  ,@(when thisarg-p
                                                      `((setq ,thisarg-p t)))
                                                  ,val))))
                              (cond
                                ((consp thisarg)
                                 (add (cadr thisarg)
                                      `(let ((,val (getf ,values ,(car thisarg)
                                                         '%not-found)))
                                         ,setdef)))
                                ((add thisarg
                                      `(let ((,val (getf ,values ,(intern (symbol-name thisarg)
                                                                          #.+keyword-package+)
                                                         '%not-found)))
                                         ,setdef)))))))
                         (aux? (let ((thisarg (car thisarg))
                                     (value (cadr thisarg)))
                                 (add thisarg value)))
                         (rest? (error/wp "Invalid argument list following &REST/&BODY"))
                         (t
                          (let ((sublist (gensym)))
                            (add sublist `(if ,values (pop ,values) (%dbind-error-missing-sublist)))
                            (rec nil nil nil nil thisarg sublist 0))))
                       (rec optional? rest? key? aux? (cdr args) values (1+ i))))))
                 (t (error/wp "Invalid lambda-list"))))))
        (rec nil nil nil nil args topv 0))
      `(let* (,@(if whole `((,whole ,values)))
              ,@(if env `((,env *compiler-env*)))
              (,topv ,(if macro?
                          (if whole
                              `(cdr ,whole)
                              `(cdr ,values))
                          values))
              ,@(nreverse decls))
         ,@body))))

(defmacro destructuring-bind (args values . body)
  (%fn-destruct nil args values body))

(defun macro-lambda (name lambda-list body)
  (let ((form (gensym "FORM")))
    (if (ordinary-lambda-list-p lambda-list)
        `(%::%fn ,name (,form)
                 (apply (lambda ,lambda-list ,@body)
                        (cdr ,form)))
        `(%::%fn ,name (,form)
                 ,(%fn-destruct t lambda-list form body)))))

(defmacro defmacro (name lambda-list . body)
  (when (%primitivep name)
    (error/wp (strcat "We shall not DEFMACRO on " name " (primitive function)")))
  (maybe-xref-info name 'defmacro)
  (check-not-locked name)
  `(%macro! ',name ,(macro-lambda name lambda-list body)))

(defun constant-value (form)
  (cond
    ((or (eq form t)
         (eq form nil)
         (numberp form)
         (stringp form)
         (keywordp form)
         (regexpp form)
         (characterp form)
         (vectorp form)
         (functionp form)
         (%:%std-instance-p form)
         (%:%structp form))
     (values t form))

    ((and (consp form)
          (eq 'quote (car form))
          (listp (cdr form))
          (null (cddr form)))
     (values t (cadr form)))

    ((and (consp form)
          (eq 'progn (car form))
          (listp (cdr form))
          (null (cddr form)))
     (constant-value (cadr form)))

    ((symbolp form)
     (cond
       ((find-var-in-compiler-env form)
        ;; XXX: support for local constants to be added when we have Smart
        ;; Compiler™, if ever.
        nil)
       ((%:%get-symbol-prop form :constant)
        (values t (symbol-value form)))))))

(defun extract-constants (list)
  (let ((const '())
        (rest '()))
    (foreach list
      (lambda (el)
        (multiple-value-bind (const? value) (constant-value el)
          (if const?
              (push value const)
              (push el rest)))))
    (values (nreverse const)
            (nreverse rest))))

(defun process-macros (form)
  (let rec ((form (macroexpand form)))
    (aif (and (consp form)
              (compiler-macro-function (car form)))
         (let ((next (funcall it form)))
           (if (eq next form)
               next
               (rec (macroexpand next))))
         form)))

(defun process-constants (form &key
                               chain
                               (max-chain 10)
                               (reduce-single t)
                               (macroexpand t)
                               (null-element nil null-element-p)
                               (cut-element nil cut-element-p))
  (when (and chain (atom chain))
    (setq chain (list chain)))
  (let ((func (car form))
        (args (cdr form))
        (changed nil))
    (when macroexpand
      (setq args
            (map1 (lambda (form)
                    (let ((expanded (process-macros form)))
                      (unless (eq expanded form)
                        (setq changed t))
                      expanded))
                  args)))
    (labels ((maybe-chain (things modified?)
               (cond
                 ((and chain
                       (cdr things)
                       (< (length things) max-chain))
                  (let rec ((things (cddr things))
                            (result `(,@chain ,(car things) ,(cadr things))))
                    (if things
                        (rec (cdr things)
                             `(,@chain ,result ,(car things)))
                        result)))
                 ((and reduce-single (not (cdr things)))
                  `(values ,(car things)))
                 (modified?
                  `(,func ,@things))
                 (t
                  form))))
      (multiple-value-bind (constants variables) (extract-constants args)
        (when (cdr constants)
          (setq constants (list (apply func constants))
                changed t))
        (when (and cut-element-p
                   (eql (car constants)
                        (car cut-element)))
          (return-from process-constants (cadr cut-element)))
        (cond
          ((null variables)
           (apply func constants))
          ((or (null constants)
               (and null-element-p
                    (eql (car constants) null-element)))
           (maybe-chain variables changed))
          (constants
           (maybe-chain (list* (car constants) variables) changed)))))))

;; let's define early some compiler macros, so that the compiler itself can
;; benefit from them.

(defmacro define-compiler-macro (name args &body body)
  (multiple-value-bind (setter name) (%:maybe-setter name)
    (maybe-xref-info name (if setter
                              'compiler-macro-setf
                              'compiler-macro))
    (let ((form (if (eq '&whole (car args))
                    (prog1
                        (cadr args)
                      (setq args (cddr args)))
                    (gensym "form"))))
      `(%hash-set (%fn ,name (,form)
                       (destructuring-bind ,args (if (eq 'funcall (car ,form))
                                                     (cddr ,form)
                                                     (cdr ,form))
                         ,@body))
                  ',(or setter name)
                  *compiler-macros*))))

(labels
    ((reduce-sum (nums)
       (cond
         ((not nums) 0)
         ((not (cdr nums)) (car nums))
         ((when (and (numberp (car nums))
                     (not (numberp (cadr nums))))
            (setq nums (list (cadr nums) (car nums)))
            nil))
         ((numberp (cadr nums))
          (cond
            ((numberp (car nums))
             (+ (car nums) (cadr nums)))
            ((= 1 (cadr nums))
             `(%:%op INC ,(car nums)))
            ((= -1 (cadr nums))
             `(%:%op DEC ,(car nums)))
            ((minusp (cadr nums))
             `(%:%op SUB ,(car nums) ,(- (cadr nums))))
            (t
             `(%:%op ADD ,(car nums) ,(cadr nums)))))
         (t
          `(%:%op ADD ,(car nums) ,(cadr nums)))))

     (reduce-sub (nums)
       (cond
         ((not (cdr nums))
          (when (numberp (car nums))
            (- (car nums))))
         ((numberp (cadr nums))
          (cond
            ((numberp (car nums))
             (- (car nums) (cadr nums)))
            ((= 1 (cadr nums))
             `(%:%op DEC ,(car nums)))
            (t
             `(%:%op SUB ,(car nums) ,(cadr nums)))))
         (t
          `(%:%op SUB ,(car nums) ,(cadr nums))))))

  (define-compiler-macro + (&whole form &rest nums)
    (or (and (null (cddr nums))
             (reduce-sum (map1 #'process-macros nums)))
        (process-constants form :chain '(%:%op ADD) :null-element 0)))

  (define-compiler-macro - (&whole form &rest nums)
    (or (and (null (cddr nums))
             (reduce-sub (map1 #'process-macros nums)))
        form)))

(define-compiler-macro * (&whole form)
  (process-constants form :null-element 1 :cut-element '(0 0)))

(define-compiler-macro 1+ (value)
  `(%op INC ,(process-macros value)))

(define-compiler-macro 1- (value)
  `(%op DEC ,(process-macros value)))

(define-compiler-macro < (&whole form &rest nums)
  (cond
    ((cddr nums) form)
    ((eql 0 (process-macros (car nums)))
     `(%op PLUSP ,(process-macros (cadr nums))))
    ((eql 0 (process-macros (cadr nums)))
     `(%op MINUSP ,(process-macros (car nums))))
    (t
     `(%op LT ,(process-macros (car nums)) ,(process-macros (cadr nums))))))

(define-compiler-macro <= (&whole form &rest nums)
  (if (cddr nums) form
      `(%op LTE ,(process-macros (car nums)) ,(process-macros (cadr nums)))))

(define-compiler-macro > (&whole form &rest nums)
  (cond
    ((cddr nums) form)
    ((eql 0 (process-macros (car nums)))
     `(%op MINUSP ,(process-macros (cadr nums))))
    ((eql 0 (process-macros (cadr nums)))
     `(%op PLUSP ,(process-macros (car nums))))
    (t
     `(%op GT ,(process-macros (car nums)) ,(process-macros (cadr nums))))))

(define-compiler-macro >= (&whole form &rest nums)
  (if (cddr nums) form
      `(%op GTE ,(process-macros (car nums)) ,(process-macros (cadr nums)))))

(define-compiler-macro = (&whole form &rest nums)
  (if (cddr nums) form
      `(%op NUMEQ ,(process-macros (car nums)) ,(process-macros (cadr nums)))))

(define-compiler-macro /= (&whole form &rest nums)
  (if (cddr nums) form
      `(%op NUMNEQ ,(process-macros (car nums)) ,(process-macros (cadr nums)))))

(define-compiler-macro plusp (val)
  `(%op PLUSP ,(process-macros val)))

(define-compiler-macro minusp (val)
  `(%op MINUSP ,(process-macros val)))

(defun identity (x) x)

(define-compiler-macro identity (x) `(prog1 ,x))

(defun complement (f)
  (lambda args
    (not (apply f args))))

(define-compiler-macro complement (f)
  `(lambda $_
     (not (apply ,f $_))))

(defun constantly (value)
  (lambda args
    (declare (ignore args))
    value))

(define-compiler-macro constantly (value)
  (cond
    ((or (safe-atom-p value)
         (and (consp value)
              (eq 'quote (car value))))
     `(lambda $_
        (declare (ignore $_))
        ,value))
    (t
     (let ((v (gensym)))
       `(let ((,v ,value))
          (lambda $_
            (declare (ignore $_))
            ,v))))))

(define-compiler-macro zerop (value)
  (cond
    ((eq value 0) t)
    (t `(= ,value 0))))

(flet ((eq-cm (form a b)
         (cond
           ((not a) `(not ,b))
           ((not b) `(not ,a))
           (t form))))
  (define-compiler-macro eq (&whole form a b)
    (eq-cm form a b))
  (define-compiler-macro eql (&whole form a b)
    (eq-cm form a b)))

(define-compiler-macro endp (lst)
  `(not ,lst))

(define-compiler-macro null (lst)
  `(not ,lst))

(define-compiler-macro strcat (&whole form &rest args)
  (let* ((changed nil)
         (args (map1 (lambda (x)
                       (cond
                         ((and (consp x)
                               (eq 'strcat (car x)))
                          (setq changed t)
                          (cdr x))
                         (t
                          (list x))))
                     args)))
    (if changed
        `(strcat ,@(apply #'append args))
        form)))

(define-compiler-macro list* (&whole form &rest args)
  (let rec ((args (map1 #'process-macros args))
            (xs '()))
    (cond
      ((and (null (cdr args))
            (not (car args)))
       `(list ,@(nreverse xs)))
      ((and (null (cdr args))
            (consp (car args))
            (eq 'list (caar args)))
       `(list ,@(nreverse xs) ,@(cdar args)))
      ((null (cdr args))
       form)
      (t
       (rec (cdr args)
            (cons (car args) xs))))))

(define-compiler-macro list (&whole form &rest args)
  (cond
    ((null args)
     nil)
    ((null (cdr args))
     `(cons ,(car args) nil))
    (t
     form)))

;; XXX: not sure this one is worth the trouble.
(define-compiler-macro append (&whole form &rest args)
  (cond
    ((null args)
     nil)
    ((null (cdr args))
     (car args))
    (t
     (let ((changed nil))
       (let rec ((args (map1 #'process-macros args))
                 (xs '()))
         (cond
           ((null args)
            (if changed
                `(append ,@(nreverse xs))
                form))

           ;; (append (list ...1) (list ...2) ...3) =>
           ;;     (append (list ...1 ...2) ...3)
           ((and (consp (car args))
                 (eq 'list (caar args))
                 (consp (cadr args))
                 (eq 'list (caadr args)))
            (setq changed t)
            (rec (cddr args)
                 (cons `(list ,@(cdar args) ,@(cdadr args))
                       xs)))

           ;; (append (list ...1) (list* ...2) ...3) =>
           ;;     (append (list* ...1 ...2) ...3)
           ((and (consp (car args))
                 (eq 'list (caar args))
                 (consp (cadr args))
                 (eq 'list* (caadr args)))
            (setq changed t)
            (rec (cddr args)
                 (cons `(list* ,@(cdar args) ,@(cdadr args))
                       xs)))

           ;; unwrap nested calls
           ((and (consp (car args))
                 (eq 'append (caar args)))
            (setq changed t)
            (rec (append (cdar args) (cdr args))
                 xs))

           (t
            (rec (cdr args)
                 (cons (car args) xs)))))))))

(defun make-compiler-env ()
  ;; :lex should match the runtime lexical environment; both
  ;; variables and functions are stored there, but the compiler
  ;; distinguiesh them and will emit different frame,index pairs.
  (make-hash :lex nil :tags nil))

(defun extend-compiler-env (rest &optional (env *compiler-env*))
  (cond
    (rest
     (let ((h (hash-copy env)))
       (let rec ((stuff rest))
         (when stuff
           (let ((key (car stuff))
                 (val (cadr stuff)))
             (%hash-set (cons val (gethash key h)) key h)
             (rec (cddr stuff)))))
       h))
    (env)))

(defmacro with-env body
  `(let ((*compiler-env* env))
     ,@body))

(defmacro with-extenv (forms . body)
  `(let ((env (extenv env ,@forms)))
     (with-env ,@body)))

(defun always-true-p (form)
  (multiple-value-bind (const? val) (constant-value form)
    (when const? (not (not val)))))

(defun always-false-p (form)
  (multiple-value-bind (const? val) (constant-value form)
    (when const? (not val))))

(defun compiler-macro-function (name &optional (env *compiler-env*))
  (unless (and env (find-in-compiler-env name :func (gethash :lex env)))
    (gethash name *compiler-macros*)))

(defun dig-declarations (exps)
  (let ((declarations nil)
        (documentation nil))
    (let rec ()
      (cond
        ((null exps))
        ((and (stringp (car exps))
              (cdr exps))
         (setq documentation (append documentation (list (pop exps))))
         (rec))
        ((and (consp (car exps))
              (eq 'declare (caar exps)))
         (setq declarations (append declarations (cdr (pop exps))))
         (rec))))
    (values exps declarations documentation)))

(defun zip-declarations (declarations)
  (when declarations
    (let ((specials nil))
      (let rec ((decl declarations))
        (when decl
          (case (caar decl)
            (special (setq specials (append specials (cdar decl)))))
          (rec (cdr decl))))
      `(:special ,(filter specials (lambda (sym)
                                     (not (%specialp sym))))))))

(defmacro with-declarations (exps &body body)
  `(multiple-value-bind (,exps declarations) (dig-declarations ,exps)
     (setq declarations (zip-declarations declarations))
     (let ((locally-special (getf declarations :special)))
       (labels ((maybe-special (name &optional init)
                  (if (%memq name locally-special)
                      (list name :var :name name :init init :special t)
                      (list name :var :name name :init init)))
                (declare-locally-special (&key except)
                  (let ((locally-special (filter locally-special
                                                 (lambda (name)
                                                   (not (%memq name except))))))
                    (when locally-special
                      (setq env
                            (extend-compiler-env
                             (list :lex
                                   (cons
                                    '%skip-count
                                    (map1-vector
                                     (lambda (name)
                                       (list name :var :name name :special t))
                                     locally-special)))
                             env))))))
         ,@body))))

(defun quote-if-you-must (x)
  (multiple-value-bind (const? val) (constant-value x)
    (if const? val `',x)))

(defconstant *lambda-syms* '(lambda λ %fn))

(defmacro defcompiler (sym args &body body)
  `(%set-symbol-prop ',sym 'compiler
                     (lambda (,@args)
                       ,@body)))

(defun compile-case (form env val? more? &key compile-expr)
  (unless (cddr form)
    (return-from compile-case
      (funcall compile-expr `(progn ,(cadr form) nil)
               env val? more?)))
  (let ((expr (cadr form))
        (cases (vector))
        (addrs (vector nil))
        (end-addr (when more?
                    (gensym "L")))
        (def-addr))
    (let ((expr-code (funcall compile-expr expr env t t))
          (body-code
           ;; generate cases array and jumptable (addrs), as well as code for
           ;; handling each case.
           (with-seq-output <<
             (block done
               (foreach (cddr form)
                 (lambda (x)
                   (when (car x)
                     (let ((label (gensym "L")))
                       (cond
                         ;; the same label will be pushed for a case that
                         ;; matches multiple constants.
                         ((listp (car x))
                          (foreach (car x)
                            (lambda (const)
                              (vector-push const cases)
                              (vector-push label addrs))))
                         ;; the default case (OTHERWISE or T) should be placed
                         ;; at index 0 in the jumptable.
                         ((or (eq (car x) t)
                              (eq (car x) 'otherwise))
                          (vector-set (setq def-addr label) addrs 0))
                         ;; normal case - one constant, one label.
                         (t
                          (vector-push (car x) cases)
                          (vector-push label addrs)))
                       ;; generate code for the current case. When it's the
                       ;; default, remember to POP the stack twice.
                       (<< (vector label)
                           (when def-addr
                             (vector #("POP")
                                     #("POP")))
                           (funcall compile-expr `(progn ,@(cdr x))
                                    env val? more?)
                           ;; when more code follows, we jump at the end of
                           ;; the CASE form.
                           (when more?
                             (vector (vector "JUMP" end-addr))))
                       ;; if we compiled the default case, we can stop.
                       (when def-addr
                         (return-from done nil)))))))
             ;; when no default case was present, we generate one which
             ;; returns NIL, or calls %ECASE-ERROR (if the form was ECASE).
             (unless def-addr
               (vector-set (setq def-addr (gensym "L")) addrs 0)
               (<< (vector def-addr))
               (cond
                 ((eq 'ecase (car form))
                  ;; XXX: this is a horrible, horrible hack. the CASE
                  ;; instruction will leave value and cases on the stack if no
                  ;; case matched, so we can now just call %ECASE-ERROR with
                  ;; 2 arguments. XXX: should we handle val/more here?
                  (<< (vector #("FGVAR" %ECASE-ERROR)
                              #("CALL" 2))))
                 (val?
                  ;; return NIL by default. remember to POP values / cases.
                  (<< (vector #("POP")
                              #("POP")
                              #("NIL"))
                      (unless more? (vector #("RET")))))
                 (t
                  ;; no value needed, but we must still POP the stack twice.
                  ;; No need to check, `more?' must be true here.
                  (<< (vector #("POP")
                              #("POP")))))))))
      ;; final code now.
      (with-seq-output <<
        (<< expr-code
            (vector (vector "CASE" addrs cases))
            body-code
            (when more?
              (vector end-addr)))))))

(defparameter *tagbody-dynest* 0
  "Will keep track of dynamic environment nesting while compiling a TAGBODY
  (specifically, UNWIND-PROTECT and CATCH forms surrounding GO)")

(defparameter *current-function* nil)

(defparameter *block-exits* nil)

(labels
    ((assert (p msg)
       (if p p (error/wp msg)))

     (arg-count (x min &optional max)
       (if max
           (assert (<= min (- (length x) 1) max) "Wrong number of arguments")
           (assert (<= min (- (length x) 1)) "Wrong number of arguments")))

     (make-environment ()
       (or *compiler-env*
           (make-compiler-env)))

     (extenv (env . rest)
       (extend-compiler-env rest env))

     (gen cmd
       (vector (as-vector cmd)))

     (find-in-env (name type env)
       (find-in-compiler-env name type env))

     (find-var (name env)
       (find-in-env name :var (gethash :lex env)))

     (find-func (name env)
       (find-in-env name :func (gethash :lex env)))

     (find-tag (name env)
       (find-in-env name :tag (gethash :tags env)))

     (find-tagbody (name env)
       (find-in-env name :tagbody (gethash :lex env)))

     (find-block (name env)
       (find-in-env name :block (gethash :lex env)))

     (find-macrolet (name env)
       (find-macrolet-in-compiler-env name env))

     (find-special (name env)
       (or (%specialp name)
           (let ((v (find-var name env)))
             (when v (getf v :special)))))

     (gen-var (name env)
       (if (find-special name env)
           (gen "GVAR" name)
           (aif (find-var name env)
                (if (eq :smac (caddr it))
                    (comp (cadddr it) env t t) ;; symbol macro expansion
                    (gen "LVAR" (car it) (cadr it)))
                (cond
                  ((when (and (boundp name)
                              (%get-symbol-prop name :constant))
                     (let ((val (symbol-value name)))
                       (when (or (numberp val)
                                 (characterp val)
                                 (symbolp val)
                                 (stringp val)
                                 (regexpp val))
                         (gen "CONST" val)))))
                  (t
                   (gen "GVAR" (unknown-variable name env)))))))

     (gen-set (name env &optional (local (find-var name env)))
       (cond
         ((find-special name env)
          (gen "GSET" name))
         (local
          (gen "LSET" (car local) (cadr local)))
         (t
          (warn-if-already-bound-constant name)
          (gen "GSET" (unknown-variable name env)))))

     (mklabel ()
       (gensym "L"))

     (macro (sym env)
       (aif (find-func sym env)
            (getf (cddr it) :macro)
            (%macro sym)))

     (unknown-function (sym)
       (unless (symbol-function sym)
         (unless (%memq sym *unknown-functions*)
           (push sym *unknown-functions*)))
       sym)

     (unknown-variable (sym env)
       (unless (or (%globalp sym)
                   (find-special sym env))
         (unless (%memq sym *unknown-variables*)
           (push sym *unknown-variables*)))
       sym)

     (function-name (sym)
       ;; Hack to handle #'(SETF STUFF). In CL it seems that the name of the
       ;; function is the list itself (SETF STUFF), but we really need to make
       ;; it a symbol.
       (or (maybe-setter sym) sym))

     (comp (x env val? more?)
       (cond
         ((symbolp x)
          (cond
            ((eq x nil) (comp-const nil val? more?))
            ((eq x t) (comp-const t val? more?))
            ((keywordp x) (comp-const x val? more?))
            (t (comp-var x env val? more?))))
         ((atom x)
          (comp-const x val? more?))
         ((case (car x)
            ((quote)
             (arg-count x 1 1)
             (comp-const (cadr x) val? more?))
            ((progn)
             (comp-seq (cdr x) env val? more?))
            ((locally)
             (comp-decl-seq (cdr x) env val? more?))
            ((prog1)
             (arg-count x 1)
             (comp-prog1 (cadr x) (cddr x) env val? more?))
            ((progv)
             (arg-count x 2)
             (comp-progv (cadr x) (caddr x) (cdddr x) env val? more?))
            ((multiple-value-prog1)
             (arg-count x 1)
             (comp-multiple-value-prog1 (cadr x) (cddr x) env val? more?))
            ((%pop)
             (arg-count x 1 1)
             (comp-pop (cadr x) env val? more?))
            ((setq)
             (comp-setq (cdr x) env val? more?))
            ((%psetq)
             (comp-psetq (cdr x) env val? more?))
            ((if)
             (arg-count x 2 3)
             (comp-if (cadr x) (caddr x) (cadddr x) env val? more?))
            ((or)
             (comp-or (cdr x) env val? more?))
            ((not null)
             (arg-count x 1 1)
             (if val?
                 (%seq (comp (cadr x) env t t)
                       (gen "NOT")
                       (if more? nil (gen "RET")))
                 (comp (cadr x) env nil more?)))
            ((c/c)
             (arg-count x 0 0)
             (%seq (if val? (gen "CC"))
                   (unless more? (gen "RET"))))
            ((let)
             (comp-let (cadr x) (cddr x) env val? more?))
            ((let*)
             (comp-let* (cadr x) (cddr x) env val? more?))
            ((multiple-value-bind)
             (comp-mvb (cadr x) (caddr x) (cdddr x) env val? more?))
            ((values)
             (comp-values (cdr x) env val? more?))
            ((labels)
             (comp-flets (cadr x) (cddr x) env t val? more?))
            ((flet)
             (comp-flets (cadr x) (cddr x) env nil val? more?))
            ((macrolet)
             (comp-macrolet (cadr x) (cddr x) env val? more?))
            ((symbol-macrolet)
             (comp-symbol-macrolet (cadr x) (cddr x) env val? more?))
            ((lambda λ)
             (when val?
               (%seq (comp-lambda nil (cadr x) (cddr x) env)
                     (unless more? (gen "RET")))))
            ((%fn)
             (when val?
               (%seq (comp-lambda (cadr x) (caddr x) (cdddr x) env)
                     (unless more? (gen "RET")))))
            ((%fn-global)
             (when val?
               (pop x) ; now the first arg is FNID (last for comp-lambda)
               (%seq (comp-lambda (cadr x) (caddr x) (cdddr x) env (car x))
                     (unless more? (gen "RET")))))
            ((function)
             (arg-count x 1 1)
             (when val?
               (let ((sym (function-name (cadr x))))
                 (cond
                   ((when (and (consp sym)
                               (%memq (car sym) *lambda-syms*))
                      (comp sym env t more?)))
                   (t
                    (assert (symbolp sym) "FUNCTION requires a symbol")
                    (let ((local (find-func sym env)))
                      (%seq (if local
                                (gen "LVAR" (car local) (cadr local))
                                (gen "FGVAR" (unknown-function sym)))
                            (unless more? (gen "RET")))))))))
            ((tagbody)
             (comp-tagbody (cdr x) env val? more?))
            ((go)
             (arg-count x 1 1)
             (comp-go (cadr x) env))
            ((block)
             (arg-count x 1)
             (comp-block (cadr x) (cddr x) env val? more?))
            ((return-from)
             (arg-count x 1 2)
             (comp-return (cadr x) (caddr x) env))
            ((catch)
             (arg-count x 1)
             (comp-catch (cadr x) (cddr x) env val? more?))
            ((throw)
             (arg-count x 2 2)
             (comp-throw (cadr x) (caddr x) env))
            ((unwind-protect)
             (arg-count x 1)
             (comp-unwind-protect (cadr x) (cddr x) env val? more?))
            ((funcall)
             (comp-apply nil (cadr x) (cddr x) env val? more?))
            ((apply)
             (comp-apply t (cadr x) (cddr x) env val? more?))
            ((%op)
             (comp-op (cadr x) (cddr x) env val? more?))
            (otherwise
             (let (it)
               (cond
                 ((setq it (and (symbolp (car x))
                                (%get-symbol-prop (car x) 'compiler)))
                  (let ((code (funcall it x env val? more? :compile-expr #'comp)))
                    (if (listp code)
                        (comp code env val? more?) ;; like define-compiler-macro
                        code ;; otherwise it's direct assembly
                        )))
                 ((setq it (and (symbolp (car x))
                                (compiler-macro-function (car x))))
                  (let* ((*compiler-macro-val?* val?)
                         (form (funcall it x)))
                    (if (eq form x)
                        (comp-call t (car x) (cdr x) env val? more?)
                        (comp form env val? more?))))
                 ((setq it (and (symbolp (car x))
                                (macro (car x) env)))
                  (comp-macroexpand it x env val? more?))
                 (t
                  (comp-call t (car x) (cdr x) env val? more?)))))))))

     (comp-op (opname args env val? more?)
       ;; We'll now compute the args (they'll remain on the stack) and generate
       ;; an operator specified by the caller, who hopefully knows what it's
       ;; doing. Such custom OP-s are assumed to be side-effect-free.
       (cond
         ((not val?)
          ;; If the value is not needed, compile arguments for potential side
          ;; effects.
          (comp-seq args env nil t))
         (t
          (%seq (comp-arguments args env)
                (if (vectorp opname)
                    opname
                    (gen (strcat opname)))
                (unless more? (gen "RET"))))))

     (comp-one-setq (name value env val? more?)
       (assert (symbolp name) "Only symbols can be SETQ")
       (let ((local (find-var name env)))
         (cond
           ((and local (eq :smac (caddr local)))
            ;; setq on symbol macro should be treated as setf on expansion
            (comp `(setf ,(cadddr local) ,value) env val? more?))
           (t
            (%seq (comp value env t t)
                  (gen-set name env local)
                  (unless val? (gen "POP"))
                  (unless more? (gen "RET")))))))

     (comp-setq (exps env val? more?)
       (cond
         ((not exps)
          (comp-const nil val? more?))
         ((not (cdr exps))
          (error/wp "Odd number of arguments to SETQ"))
         ((not (cddr exps))
          (comp-one-setq (car exps) (cadr exps) env val? more?))
         (t (%seq (comp-one-setq (car exps) (cadr exps) env nil t)
                  (comp-setq (cddr exps) env val? more?)))))

     (comp-psetq (exps env val? more?)
       (with-seq-output <<
         (let ((names (let rec ((exps exps)
                                (ret nil))
                        (if (not exps) ret
                            (let ((name (car exps))
                                  (value (cadr exps)))
                              (<< (comp value env t t))
                              (rec (cddr exps) (cons name ret)))))))
           (foreach names
             (lambda (name)
               (<< (gen-set name env)
                   (gen "POP")))))
         (<< (comp-const nil val? more?))))

     (comp-const (x val? more?)
       (when val?
         (%seq (gen "CONST" x)
               (unless more? (gen "RET")))))

     (comp-var (x env val? more?)
       (when val?
         (%seq (gen-var x env)
               (unless more? (gen "RET")))))

     (comp-seq (exps env val? more?)
       (cond
         ((not exps) (comp-const nil val? more?))
         ((not (cdr exps)) (comp (car exps) env val? more?))
         (t (%seq (comp (car exps) env nil t)
                  (comp-seq (cdr exps) env val? more?)))))

     (comp-decl-seq (exps env val? more?)
       (with-declarations exps
         (declare-locally-special)
         (with-env (comp-seq exps env val? more?))))

     (comp-multiple-value-prog1 (first rest env val? more?)
       (cond
         ((not val?)
          (comp-seq (list* first rest) env nil more?))
         (rest
          (%seq (comp first env t t)
                (comp-seq rest env nil t)
                (unless more? (gen "RET"))))
         (t
          (comp first env t more?))))

     (comp-prog1 (first rest env val? more?)
       (cond
         ((not val?)
          (comp-seq (list* first rest) env nil more?))
         (rest
          (%seq (comp first env t t)
                (gen "VALUES" 1)
                (comp-seq rest env nil t)
                (unless more? (gen "RET"))))
         (t
          (%seq (comp first env t t)
                (gen "VALUES" 1)
                (unless more? (gen "RET"))))))

     (comp-progv (names values body env val? more?)
       (cond
         ((and body names)
          (%seq (comp names env t t)
                (comp values env t t)
                (gen "PROGV")
                (comp-seq body env val? more?)
                (if more?
                    (gen "UNFR" 0 1)
                    (gen "RET"))))
         (t
          (comp-seq (append values body) env val? more?))))

     (comp-pop (name env val? more?)
       (assert (symbolp name) (strcat "%POP expects a symbol, got: " name))
       (%seq (if (find-special name env)
                 (gen "GLPOP" name)
                 (aif (find-var name env)
                      (if (eq :smac (caddr it))
                          (error/wp "%POP called on symbol macro: " name)
                          (gen "LPOP" (car it) (cadr it)))
                      (gen "GLPOP" (unknown-variable name env))))
             (unless val? (gen "POP"))
             (unless more? (gen "RET"))))

     (comp-arguments (exps env)
       (with-seq-output <<
         (foreach exps
           (lambda (exp)
             (<< (comp exp env t t))))))

     (comp-block (name forms env val? more?)
       (assert (symbolp name) (strcat "BLOCK expects a symbol, got: " name))
       (let* ((exit (gensym))
              (*block-exits* (cons (cons name exit) *block-exits*)))
         (or (catch exit
               (with-env (comp-seq forms env val? more?)))
             (let ((label (gensym "block"))
                   (*tagbody-dynest* 0))
               (%seq (gen "BLOCK")
                     (with-extenv (:lex (vector (list name :block label exit val? more?)))
                       (comp-seq forms env val? more?))
                     (vector label)
                     (if more?
                         (gen "UNFR" 1 0)
                         (gen "RET")))))))

     (comp-return (name value env)
       (assert (symbolp name) (strcat "RETURN-FROM expects a symbol, got: " name))
       (let* ((exit (cdr (%assq name *block-exits*)))
              (block (or (find-block name env) (throw exit nil)))
              (data (cddr block))
              (label (pop data))
              (label-exit (pop data))
              (val? (pop data))
              (more? (pop data)))
         (unless (eq exit label-exit)
           ;; we're in a different (nested) block than the one we found; bail out.
           (throw exit nil))
         (%seq (comp value env val? t)
               (cond
                 ((and (zerop (car block))
                       (zerop *tagbody-dynest*))
                  (gen "JUMP" label))
                 (val?
                  (gen "LRET" label (car block)))
                 (t
                  (gen "LJUMP" label (car block)))))))

     (comp-tagbody (forms env val? more? &optional no-long-jumps)
       ;; a TAGBODY introduces a single return point in the lexical
       ;; environment; this is necessary because we can jump to a tag
       ;; from a nested environment, so the runtime will need to save
       ;; the stack length and current environment for each tagbody.
       ;; a GO instruction will fetch the TAGBODY variable that it
       ;; refers to, restore that environment and jump to the
       ;; specified index.
       (with-seq-output <<
         (let ((tags (list nil))
               (tbody (gensym "tagbody"))
               (opts (list :long nil)))
           ;; pass 1: fetch tags
           (let rec ((forms forms)
                     (p tags))
             (when forms
               (if (atom (car forms))
                   (let ((cell (list (list (car forms)
                                           :tag tbody (gensym "tag")))))
                     (rec (cdr forms) (%rplacd p cell)))
                   (rec (cdr forms) p))))
           (pop tags)
           (cond
             ((null tags)
              (<< (comp-seq forms env nil t)
                  (comp-const nil val? more?)))
             ((let ((orig-env env)
                    (frame (vector (list* tbody :tagbody opts))))
                (when no-long-jumps
                  (setq frame (cons '%skip-count frame)))
                (with-extenv (:tags (as-vector tags) :lex frame)
                  (unless no-long-jumps
                    (<< (gen "BLOCK")))           ; define the tagbody entry
                  (let ((*tagbody-dynest* 0))
                    (foreach forms
                      (lambda (x)
                        (if (atom x)
                            (<< (vector (cadddr (pop tags)))) ; label
                            (<< (comp x env nil t))))))

                  ;; When no LJUMP has been compiled for this TAGBODY, redo
                  ;; everything with long jumps disabled. This is a bit ugly
                  ;; as we start from scratch, but it's easiest to implement
                  ;; this way.
                  (when (and (not no-long-jumps)
                             (not (getf opts :long)))
                    (return-from comp-tagbody
                      (comp-tagbody forms orig-env val? more? t)))

                  (when val? (<< (gen "NIL"))) ; tagbody returns NIL
                  (unless no-long-jumps
                    (<< (gen "UNFR" 1 0)))        ; pop the tagbody from the env
                  (unless more? (<< (gen "RET"))))))))))

     (comp-go (tag env)
       (let ((pos (find-tag tag env)))
         (assert pos (strcat "TAG " tag " not found"))
         (let* ((tbody (find-tagbody (caddr pos) env))
                (i (car tbody)))
           (cond
             ((and (zerop i)
                   (zerop *tagbody-dynest*))
              (gen "JUMP" (cadddr pos)))
             (t
              (%putf (cddr tbody) :long t)
              (gen "LJUMP" (cadddr pos) i))))))

     (comp-if (pred then else env val? more?)
       (cond
         ((always-true-p pred)
          (comp then env val? more?))
         ((always-false-p pred)
          (comp else env val? more?))
         ((and (consp pred)
               (%memq (car pred) #(not null)))
          (comp-if (cadr pred) else then env val? more?))
         (t
          (let ((pcode (comp pred env t t))
                (tcode (comp then env val? more?))
                (ecode (comp else env val? more?)))
            (cond
              ((equalp tcode ecode)
               (%seq (comp pred env nil t)
                     tcode))
              ((zerop (length tcode))
               (let ((l2 (mklabel)))
                 (%seq pcode
                       (gen "TJUMP" l2)
                       ecode
                       (vector l2)
                       (if more? nil (gen "RET")))))
              ((zerop (length ecode))
               (let ((l1 (mklabel)))
                 (%seq pcode
                       (gen "FJUMP" l1)
                       tcode
                       (vector l1)
                       (if more? nil (gen "RET")))))
              (t
               (let ((l1 (mklabel))
                     (l2 (if more? (mklabel))))
                 (%seq pcode
                       (gen "FJUMP" l1)
                       tcode
                       (if more? (gen "JUMP" l2))
                       (vector l1)
                       ecode
                       (if more? (vector l2))))))))))

     (comp-or (exps env val? more? &optional l1)
       (cond
         ((null exps)
          (comp-const nil val? more?))
         ((and (consp (car exps))
               (eq 'or (caar exps)))
          (comp-or (append (cdar exps) (cdr exps))
                   env val? more? l1))
         ((cdr exps)
          (cond
            ((always-true-p (car exps))
             (comp (car exps) env val? more?))
            ((always-false-p (car exps))
             (comp-or (cdr exps) env val? more? l1))
            (l1
             (%seq (comp (car exps) env t t)
                   (gen (if val? "TJUMPK" "TJUMP") l1)
                   (comp-or (cdr exps) env val? more? l1)))
            (t
             (let ((l1 (mklabel)))
               (%seq (comp (car exps) env t t)
                     (gen (if val? "TJUMPK" "TJUMP") l1)
                     (comp-or (cdr exps) env val? more? l1)
                     (vector l1)
                     (unless more? (gen "RET")))))))
         (t
          (comp (car exps) env val? more?))))

     (comp-apply (apply? f args env val? more?)
       (cond
         ((and (consp f)
               (eq (car f) 'function)
               (symbolp (cadr f))
               (find-func (cadr f) env))
          (comp-call t (cadr f) args env val? more? :apply apply?))
         ((or (safe-atom-p f)
              (and (consp f)
                   (or (%memq (car f) *lambda-syms*)
                       (eq (car f) 'function)))
              (let rec ((args args))
                (if (not args)
                    t
                    (and (safe-atom-p (car args))
                         (rec (cdr args))))))
          (comp-call nil f args env val? more? :apply apply?))
         (t
          (comp-call t (if apply? 'apply 'funcall)
                     (list* f args) env val? more? :apply apply?))))

     ;; XXX: this got too messy and I should revisit and perhaps rewrite. What
     ;; even is LOCAL here?
     (comp-call (local f args env val? more? &key apply)
       (labels ((mkret (the-function self-call)
                  (cond
                    ((and more? self-call)
                     (let ((k (mklabel)))
                       (%seq (gen "SAVE" k)
                             (comp-arguments args env)
                             (gen "SELF" (if apply (- (length args)) (length args)))
                             (vector k)
                             (unless val? (gen "POP")))))
                    (more? (let ((k (mklabel)))
                             (%seq (gen "SAVE" k)
                                   (comp-arguments args env)
                                   the-function
                                   (gen (if apply "APPLY" "CALL") (length args))
                                   (vector k)
                                   (unless val? (gen "POP")))))
                    (self-call
                     (%seq (comp-arguments args env)
                           (gen "SELF" (if apply (- (length args)) (length args)))))
                    (t (%seq (comp-arguments args env)
                             the-function
                             (gen (if apply "APPLY" "CALL") (length args))))))
                (maybe-inline-global (f)
                  (when (and (not apply)
                             (%get-symbol-prop f :inline))
                    (let ((lambda-list (%get-symbol-prop f :lambda-list))
                          (body (%get-symbol-prop f :lambda-body)))
                      (when body
                        (let ((form (inline-call f args lambda-list body)))
                          (unless (eq form 'decline)
                            (return-from maybe-inline-global
                              (comp form env val? more?)))))))
                  (mkret (gen "FGVAR" (unknown-function f))
                         (and *current-function*
                              (eq *current-function*
                                  (%:%get-symbol-prop f :fnid))))))
         (cond
           ((or (numberp f)
                (stringp f)
                (regexpp f)
                (characterp f)
                (vectorp f)
                (hash-table-p f))
            (error/wp (strcat f " is not a function")))
           ((and local (symbolp f))
            (let ((localfun (find-func f env)))
              (cond
                (localfun
                 (mkret (gen "LVAR" (car localfun) (cadr localfun))
                        (and *current-function*
                             (eq *current-function*
                                 (getf (cddr localfun) :fnid)))))
                ((%primitivep f)
                 (if (and (not val?) (not (%prim-side-effects f)))
                     (comp-seq args env nil more?)
                     (%seq (comp-arguments args env)
                           (gen "PRIM" f (length args))
                           (unless val? (gen "POP"))
                           (unless more? (gen "RET")))))
                ((or (eq f t) (eq f nil))
                 (error/wp (strcat f " is not a function")))
                (t
                 (maybe-inline-global f)))))
           ((and (not local)
                 (consp f)
                 (eq (car f) 'quote)
                 (symbolp (cadr f)))
            ;; (funcall 'stuff ...)
            (maybe-inline-global (cadr f)))
           ((and (consp f)
                 (%memq (car f) *lambda-syms*))
            (cond
              ((and (not (cadr f)) (not args))
               (comp-decl-seq (cddr f) env val? more?))
              (t
               ;; This is the case for (apply (lambda ...) ...), or
               ;; (funcall (lambda ...) ...), or ((lambda ...) ...).
               ;; We inline the function, instead of consing a closure and
               ;; then call it. Of course, it would be nice if we would also
               ;; do compile-time argument matching and perhaps avoid the
               ;; XARGS overhead, but oh well.. good enough for now.
               (%seq (comp-arguments args env)
                     ;; this sets the machine n_args value, which is required
                     ;; by the function header (either ARGS, ARG_ or XARGS).
                     (gen "NARGS" (if apply (- (length args)) (length args)))
                     (let ((name (when (eq (pop f) '%fn)
                                   (pop f)))
                           (args (pop f))
                           (body f))
                       (comp-inner-lambda name args body env val? more?))))))
           (t (mkret (comp f env t t) nil)))))

     (comp-simple-lambda (name required rest body env val? more?)
       (with-seq-output <<
         (with-declarations body
           (<< (gen (if rest "ARG_" "ARGS")
                    (length required)))
           (let ((args (if rest
                           (append required (list rest))
                           required))
                 (specials 0))
             (foreach/index args
               (lambda (name index)
                 (when (or (%specialp name)
                           (%memq name locally-special))
                   (incf specials)
                   (<< (gen "BIND" name index)))))
             (cond
               (args
                (setq env (extenv env :lex (map1-vector #'maybe-special args)))
                (declare-locally-special :except args)
                (<< (with-env (comp-lambda-body name body env val? more?)))
                (when more?
                  (<< (gen "UNFR" 1 specials))))
               (t
                (declare-locally-special)
                (<< (with-env (comp-lambda-body name body env val? more?)))))))))

     (comp-extended-lambda
         (name body env val? more?
               &key required optional rest key has-key aux aok names
               &aux
               (index 0)
               (envcell (vector))
               (specials 0))
       (with-declarations body
         (with-seq-output <<
           (setq env (extenv env :lex envcell))
           (labels ((newarg (name)
                      (%vector-push envcell (maybe-special name))
                      (when (or (%specialp name)
                                (%memq name locally-special))
                        (incf specials)
                        (<< (gen "BIND" name index)))
                      (incf index))
                    (newdef (name defval supplied-p)
                      (unless supplied-p
                        (setq supplied-p (gensym (strcat name "-SUPPLIED-P"))))
                      (newarg supplied-p)
                      (when defval
                        (let ((l1 (mklabel)))
                          (<< (gen "LVAR" 0 (1- index)) ;; supplied-p
                              (gen "TJUMP" l1)          ;; if T then it's passed
                              (with-env
                                (comp defval env t t))  ;; compile default value
                              (gen "LSET" 0 index)      ;; set arg value in env
                              (gen "POP")               ;; discard from stack
                              (vector l1))))
                      (newarg name)))
             (<< (gen "XARGS"
                      (length required)
                      (length optional)
                      (if rest 1 0)
                      (when has-key (map1-vector #'caar key))
                      aok))
             (foreach required #'newarg)
             (foreach optional
               (lambda (opt)
                 (newdef (car opt) (cadr opt) (caddr opt))))
             (when rest (newarg rest))
             (foreach key
               (lambda (key)
                 (newdef (cadar key) (cadr key) (caddr key))))
             (foreach aux
               (lambda (aux)
                 (let ((name (car aux))
                       (defval (cadr aux)))
                   (when defval
                     (<< (with-env (comp defval env t t))
                         (gen "VAR")))
                   (newarg name))))
             (declare-locally-special :except names)
             (<< (with-env (comp-lambda-body name body env val? more?)))
             (when more?
               (<< (gen "UNFR" 1 specials)))))))

     (comp-inner-lambda (name args body env val? more?)
       (let* ((parsed (parse-lambda-list args))
              (required (getf parsed :required))
              (rest (getf parsed :rest)))
         (cond
           ((or (getf parsed :optional)
                (getf parsed :key)
                (getf parsed :has-key)
                (getf parsed :aok)
                (getf parsed :aux))
            (apply #'comp-extended-lambda name body env val? more? parsed))
           (t
            (comp-simple-lambda name required rest body env val? more?)))))

     (comp-lambda (name args body env &optional fnid)
       (let ((*current-function* fnid))
         (prog2
             (incf *tagbody-dynest*)
             (gen "FN" (comp-inner-lambda name args body env t nil) name)
           (decf *tagbody-dynest*))))

     (comp-lambda-body (name body env val? more?)
       (if name
           (comp-block name body env val? more?)
           (comp-seq body env val? more?)))

     (get-bindings (bindings vars?)
       (let (names vals)
         (foreach bindings
           (lambda (x)
             (if (consp x)
                 (progn (push (if vars? (cadr x) (cdr x)) vals)
                        (setq x (car x)))
                 (if vars?
                     (push nil vals)
                     (error/wp "Malformed LABELS/FLET/MACROLET")))
             (unless vars?
               (setq x (function-name x)))
             (when (and (not vars?)
                        (%memq x names))
               (error/wp "Duplicate name in LABELS/FLET/MACROLET"))
             (push x names)))
         (list (nreverse names) (nreverse vals))))

     (comp-flets (bindings body env labels? val? more?)
       (cond
         (bindings
          (with-seq-output <<
            (let* ((bindings (get-bindings bindings nil))
                   (names (car bindings))
                   (funcs (cadr bindings))
                   (len (length names))
                   (fnids nil))
              (flet ((extenv ()
                       (setq env (extenv env :lex
                                         (map1-vector
                                          (lambda (name)
                                            `(,name :func
                                              ,@(when labels?
                                                  (let ((id (list nil)))
                                                    (push id fnids)
                                                    `(:fnid ,id)))))
                                          names)))
                       (<< (gen "FRAME"))))
                (when labels?
                  (extenv)
                  (setq fnids (nreverse fnids)))
                (map2 (lambda (name func)
                        (<< (with-env (comp-lambda name (car func) (cdr func) env
                                                   (when labels?
                                                     (pop fnids))))))
                      names funcs)
                (unless labels? (extenv))
                (<< (if (> len 1) (gen "VARS" len) (gen "VAR")))
                (cond
                  (more?
                   (<< (with-env (comp-decl-seq body env val? t))
                       (gen "UNFR" 1 0)))
                  (t
                   (<< (with-env (comp-decl-seq body env val? nil)))))))))
         (t
          (comp-decl-seq body env val? more?))))

     (comp-macrolet-function (def)
       (let ((name (car def))
             (args (cadr def))
             (body (cddr def)))
         (compile (macro-lambda name args body))))

     (comp-macrolet (bindings body env val? more?)
       (when bindings
         (setq env (extenv env :lex
                           (cons '%skip-count
                                 (map1-vector
                                  (lambda (el)
                                    (list (car el) :func
                                          :macro (comp-macrolet-function el)))
                                  bindings)))))
       (with-env (comp-decl-seq body env val? more?)))

     (comp-symbol-macrolet (bindings body env val? more?)
       (when bindings
         (setq env (extenv env :lex
                           (cons '%skip-count
                                 (map1-vector
                                  (lambda (el)
                                    (list (car el) :var
                                          :smac (cadr el)))
                                  bindings)))))
       (with-env (comp-decl-seq body env val? more?)))

     (comp-macroexpand (expander form env val? more?)
       ;; Do not attempt to cache the expansion by form. The same form might
       ;; be legitimately expanded multiple times in different environments
       ;; (e.g. symbol-macros or macrolet).
       (let ((expansion (funcall expander form)))
         (with-env (comp expansion env val? more?))))

     (comp-mvb (names values-form body env val? more?)
       (cond
         ((null body)
          (comp-seq (list values-form nil) env val? more?))
         (names
          (with-seq-output <<
            (<< (comp values-form env t t)
                (gen "MVB" (length names)))
            (with-declarations body
              (let ((specials 0))
                (foreach/index names
                  (lambda (name index)
                    (when (or (%specialp name)
                              (%memq name locally-special))
                      (incf specials)
                      (<< (gen "BIND" name index)))))
                (setq env (extenv env :lex (map1-vector #'maybe-special names)))
                (declare-locally-special :except names)
                (cond
                  (more?
                   (<< (with-env (comp-seq body env val? t))
                       (gen "UNFR" 1 specials)))
                  (t
                   (<< (with-env (comp-seq body env val? nil)))))))))
         (t
          (%seq (comp values-form env nil t)
                (comp-decl-seq body env val? more?)))))

     (comp-values (forms env val? more?)
       (cond
         (val?
          (%seq (comp-arguments forms env)
                (gen "VALUES" (length forms))
                (unless more? (gen "RET"))))
         (t
          (comp-seq forms env nil more?))))

     (comp-named-let (looop bindings body env val? more?)
       (let ((names (map1 (lambda (x)
                            (if (consp x) (car x) x))
                          bindings)))
         (comp `(labels ((,looop ,names
                           ,@body))
                  (,looop ,@(map1 (lambda (x)
                                    (if (consp x) (cadr x)))
                                  bindings)))
               env val? more?)))

     (comp-let (bindings body env val? more?)
       (cond
         ((null bindings)
          (comp-decl-seq body env val? more?))
         ((symbolp bindings)
          (comp-named-let bindings (pop body) body env val? more?))
         ((null body)
          (comp-seq `(,@(cadr (get-bindings bindings t)) nil) env val? more?))
         (t
          (with-seq-output <<
            (with-declarations body
              (let* ((bindings (get-bindings bindings t))
                     (names (car bindings))
                     (vals (cadr bindings))
                     (specials 0))
                (foreach vals (lambda (val) (<< (comp val env t t))))
                (<< (gen "LET" (length names)))
                (foreach/index names
                  (lambda (name index)
                    (when (or (%specialp name)
                              (%memq name locally-special))
                      (incf specials)
                      (<< (gen "BIND" name index)))))
                (setq env (extenv env :lex (map1-vector #'maybe-special names)))
                (declare-locally-special :except names)
                (cond
                  (more?
                   (<< (with-env (comp-seq body env val? t))
                       (gen "UNFR" 1 specials)))
                  (t
                   (<< (with-env (comp-seq body env val? nil)))))))))))

     (comp-let* (bindings body env val? more?)
       (cond
         ((null bindings)
          (comp-decl-seq body env val? more?))
         ((null (cdr bindings))
          (comp-let bindings body env val? more?))
         ((and (null (cdr body))
               (consp (car body))
               (eq 'let* (caar body)))
          (comp-let* (append bindings (cadar body))
                     (cddar body)
                     env val? more?))
         (t
          (with-seq-output <<
            (with-declarations body
              (let* ((bindings (get-bindings bindings t))
                     (names (car bindings))
                     (vals (cadr bindings))
                     (specials 0)
                     (index 0)
                     (envcell (vector)))
                (setq env (extenv env :lex envcell))
                (<< (gen "FRAME"))
                (map2 (lambda (name x)
                        (<< (with-env (comp x env t t))
                            (gen "VAR")
                            (when (or (%specialp name)
                                      (%memq name locally-special))
                              (incf specials)
                              (gen "BIND" name index)))
                        (incf index)
                        (%vector-push envcell (maybe-special name)))
                      names vals)
                (declare-locally-special :except names)
                (cond
                  (more?
                   (<< (with-env (comp-seq body env val? t))
                       (gen "UNFR" 1 specials)))
                  (t
                   (<< (with-env (comp-seq body env val? nil)))))))))))

     (comp-catch (tag body env val? more?)
       (if body
           (prog2
               (incf *tagbody-dynest*)
               (let ((k1 (mklabel)))
                 (%seq (comp tag env t t)
                       (gen "CATCH" k1)
                       ;; we still want body to leave the value on the stack,
                       ;; so in normal termination it wouldn't be popped twice.
                       (comp-seq body env t more?)
                       (gen "UNFR" 0 1)
                       (vector k1)
                       (unless val? (gen "POP"))
                       (unless more? (gen "RET"))))
             (decf *tagbody-dynest*))
           (comp-const nil val? more?)))

     (comp-throw (tag ret env)
       (%seq (comp tag env t t)
             (comp ret env t t)
             (gen "THROW")))

     (comp-unwind-protect (form cleanup env val? more?)
       (if cleanup
           (prog2
               (incf *tagbody-dynest*)
               (let ((k (mklabel)))
                 (%seq (gen "UPOPEN" k)
                       (comp form env val? t) ; if val? is T, this leaves it on the stack
                       (gen "UPEXIT")
                       (vector k)
                       (comp-seq cleanup env nil t) ; result of cleanup code not needed
                       (gen "UPCLOSE")
                       (if more? nil (gen "RET"))))
             (decf *tagbody-dynest*))
           (comp form env val? more?)))

     (compile (exp)
       (assert (and (consp exp)
                    (%memq (car exp) *lambda-syms*))
               "Expecting (LAMBDA (...) ...) in COMPILE")
       (%eval-opcode (comp exp (make-environment) t nil)))

     (compile-string (str &optional (*current-file* *current-file*) progress)
       (let ((reader (lisp-reader str 'EOF))
             (all-code (vector))
             (link-addr 0)
             (*xref-info* (vector))
             (env (make-environment))
             (delayed ()))
         (labels ((comp1 (form)
                    (let ((code (with-env (comp form env nil t))))
                      (when code
                        (if *delay-eval*
                            (push (setq code (%assemble-opcode code))
                                  delayed)
                            (setq code (%assemble-and-exec-opcode code)))
                        (setq code (copy-seq code))
                        (%relocate-code code link-addr)
                        (setq link-addr (+ link-addr (length code)))
                        (%seq-cat all-code (list code)))))
                  (rec ()
                    (let* ((token (funcall reader :toplevel))
                           (form (cdr token)))
                      (when (or (eq form 'EOF)
                                (zerop (mod (%stream-col *trace-output*) 70)))
                        (when progress
                          (%stream-put *trace-output* #\Newline)))
                      (unless (eq form 'EOF)
                        (when progress
                          (%stream-put *trace-output* "."))
                        (let ((*current-pos* (car token))
                              (*delay-eval* nil))
                          (comp1 form))
                        (rec)))))
           (rec)
           (let ((xref *xref-info*)
                 (*xref-info* nil))
             (when (and *current-file* (plusp (length xref)))
               (comp1 `(%grok-xref-info ,*current-file* ,xref))))
           (unwind-protect
               (%serialize-code all-code (make-hash))
             (foreach (nreverse delayed) #'%eval-code)))))

     (compile-bundle (files output)
       (let ((all-code (vector))
             (link-addr 0)
             (env (make-environment)))
         (labels
             ((comp-one-form (form)
                (let ((code (with-env (comp form env nil t))))
                  (when code
                    (setq code (%assemble-and-exec-opcode code))
                    (setq code (copy-seq code))
                    (%relocate-code code link-addr)
                    (setq link-addr (+ link-addr (length code)))
                    (%seq-cat all-code (list code)))))

              (comp-forms (reader)
                (let* ((token (funcall reader :toplevel))
                       (form (cdr token)))
                  (unless (eq form 'EOF)
                    (let ((*current-pos* (car token)))
                      (comp-one-form form))
                    (comp-forms reader)))))

           (foreach files
             (lambda (file)
               (%stream-put *trace-output* (strcat ";; Compiling " file "..." #\Newline))
               (%gensym-reset)
               (let* ((*package* *package*)
                      (*readtable* *readtable*)
                      (*enable-inline* *enable-inline*)
                      (*current-file* file)
                      (*xref-info* (vector))
                      (input (%:%http-request (make-url file)))
                      (reader (lisp-reader input 'EOF)))
                 (comp-forms reader)
                 (when (plusp (length *xref-info*))
                   (comp-one-form `(%grok-xref-info ,*current-file* ,*xref-info*))))))

           (let ((serial (%:%serialize-code all-code (make-hash))))
             (when output
               (%:%http-request output nil nil "PUT" serial))
             (%stream-put *trace-output* ";; writing " (length serial)
                          " characters to " output #\Newline)
             nil)))))

  (set-symbol-function! 'compile #'compile)
  (set-symbol-function! '%compile-string #'compile-string)
  (set-symbol-function! 'compile-bundle #'compile-bundle))

;; (if (if *xref-info*
;;         (< (setq *build-count* (1+ *build-count*)) 3))
;;     (%:console.log "Rebuild" *build-count*)
;;     (throw 'compiler 'restart))

(defun compile-string args
  (let rec ()
    (let ((result (catch 'compiler
                    (apply #'%compile-string args))))
      (if (eq result 'restart)
          (rec)
          result))))

(defun %with-undefined-warnings (thunk)
  (let ((*unknown-functions* nil)
        (*unknown-variables* nil))
    (multiple-value-prog1
        (funcall thunk)
      (foreach *unknown-functions*
        (lambda (sym)
          (unless (symbol-function sym)
            (warn (strcat "Unknown function: " sym)))))
      (foreach *unknown-variables*
        (lambda (sym)
          (unless (or (%globalp sym)
                      (%specialp sym))
            (warn (strcat "Undefined variable: " sym))))))))

(defmacro with-undefined-warnings body
  `(%with-undefined-warnings (lambda () ,@body)))

(defun eval (expr)
  (with-undefined-warnings
    ((compile (list 'lambda nil expr)))))

(defun eval-string (str)
  (with-undefined-warnings
    (let ((reader (lisp-reader str 'EOF)))
      (labels ((rec (last expr)
                 (if (eq expr 'EOF) last
                     (rec ((compile (list 'lambda nil expr)))
                          (cdr (funcall reader :toplevel))))))
        (rec nil (cdr (funcall reader :toplevel)))))))

(defun %load-from-code (code filename)
  (let ((*package* *package*)
        (*readtable* *readtable*)
        (*enable-inline* *enable-inline*))
    (with-undefined-warnings
      (compile-string code filename))
    nil))

(defun %load (url)
  (%stream-put *trace-output* (strcat ";; Loading " url #\Newline))
  (let ((code (%:%http-request (make-url url))))
    (unless code (error (strcat "Unable to load file: " url)))
    (with-undefined-warnings
      (%gensym-reset)
      (compile-string code url))))

(defun make-url (url)
  (if *url-prefix*
      (strcat *url-prefix* url)
      url))

(defun load (url)
  (let ((*package* *package*)
        (*readtable* *readtable*)
        (*enable-inline* *enable-inline*))
    (%load url)
    nil))

;;; multiple values

(defmacro multiple-value-call (fn &rest values)
  `(apply ,fn (nconc ,@(map1 (lambda (form)
                               `(multiple-value-list ,form))
                             values))))

(defun values-list (list)
  (apply #'values list))

(defun macroexpand-1 (form &optional (*compiler-env* *compiler-env*))
  (cond
    ((atom form)
     (or (find-symbol-macrolet-in-compiler-env form) form))
    ((and (eq 'progn (car form))
          (null (cdr form)))
     nil)
    (t
     (aif (or (find-macrolet-in-compiler-env (car form))
              (%macro (car form)))
          (let ((%:*sealed-packages* nil))
            (funcall it form))
          form))))

(defun macroexpand (form &optional (*compiler-env* *compiler-env*))
  (let ((result (macroexpand-1 form)))
    (if (eq result form)
        result
        (macroexpand result))))

(defcompiler case (&rest args)
  (apply #'compile-case args))

(defcompiler ecase (&rest args)
  (apply #'compile-case args))

(defparameter *core-files*
  '("lisp/compiler.lisp"
    "lisp/init.lisp"
    "lisp/array.lisp"
    "lisp/byte.lisp"
    "lisp/hash.lisp"
    "lisp/type.lisp"
    "lisp/macroexpand.lisp"
    "lisp/format.lisp"
    "lisp/struct.lisp"
    "lisp/loop.lisp"
    "lisp/list.lisp"
    "lisp/seq.lisp"
    "lisp/closette.lisp"
    "lisp/printer.lisp"
    "lisp/conditions.lisp"
    "lisp/thread.lisp"
    "lisp/stream.lisp"
    "lisp/ffi.lisp"
    "lisp/epilogue.lisp"
    "ide/ide.lisp"))

(defun make-fasl-bundle (&optional (output "slip-bundle.fasl"))
  (%gensym-reset)
  (with-undefined-warnings
    (let ((*features* (cons :slip/final-bundle *features*)))
      (compile-bundle *core-files* output))))

(defun recompile-everything ()
  (let ((files (list* "lisp/compiler.lisp" ;; compile this one twice.
                      *core-files*)))
    ;; generate individual fasl-s
    (foreach files
      (lambda (file)
        (let* ((file (make-url file))
               (input (%:%http-request file))
               (code (with-undefined-warnings
                       (%stream-put *trace-output* "Compiling " file)
                       (%gensym-reset)
                       (let ((*package* *package*)
                             (*readtable* *readtable*)
                             (*enable-inline* *enable-inline*))
                         (compile-string input file t))))
               (output (%:regexp-replace file #/\.lisp$/ ".fasl")))
          (%:%http-request output nil nil "PUT" code)
          (%stream-put *trace-output* "✓ " output " (" (length code) " characters)" #\Newline #\Newline))))
    (%stream-put *trace-output* #\Newline ";; Making the bundle" #\Newline)
    (make-fasl-bundle)))

;;;

;; (defconstant *id-test-hash* (make-hash :foo 1 :bar 2))
;; (%hash-set *id-test-hash* :self *id-test-hash*)
;; (defun test-serialization-hash ()
;;   (eq #.*id-test-hash* #.*id-test-hash*))

;; (defconstant *id-test-list* '(foo bar))
;; (defun test-serialization-identity ()
;;   (eq '#.*id-test-list* '#.*id-test-list*))

;; (defun test-serialization-identity2 ()
;;   (eq *id-test-list* *id-test-list*))

;; (defparameter *id-test-circular* (list 'a))
;; (%rplacd *id-test-circular* *id-test-circular*)
;; (defun test-serialization-circular ()
;;   (eq '#.*id-test-circular* '#.*id-test-circular*))

;; (defconstant *id-test-array* #(1 2 3))
;; (defun test-serialization-array ()
;;   (eq '#.*id-test-array* '#.*id-test-array*))

;; (defparameter *id-test-array-circular* (vector 'a 'self))
;; (vector-set *id-test-array-circular* *id-test-array-circular* 1)
;; (defun test-serialization-array-circular ()
;;   (eq '#.*id-test-array-circular* '#.*id-test-array-circular*))

EOF

(let ((*current-file* "compiler.lisp"))
  (console.print (compile-string (%js-eval "window.CURRENT_FILE"))))
