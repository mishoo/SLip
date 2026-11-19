;;;; From: https://github.com/mdbergmann/cl-amiga/blob/a21e1cb4e1138311cdbf675b1851d146a4064d84/LICENSE
;;;; Copyright 2024-2026 Manfred Bergmann
;;;; https://github.com/mdbergmann/cl-amiga/blob/a21e1cb4e1138311cdbf675b1851d146a4064d84/LICENSE
;;;;
;;;; It appears to be LLM-generated, but it's more complete than my own LOOP
;;;; implementation. Adding it here in my playground so I can mess with it.

(defpackage :clamiga-loop
  (:use :sl)
  (:shadow sl:loop)
  (:export #:loop))

(in-package :clamiga-loop)

(defun %loop-keyword-p (sym name)
  "Check if SYM is a symbol whose name matches NAME."
  (and (symbolp sym)
       (string= (symbol-name sym) name)))

(defun %loop-keyword-sym-p (sym)
  "Check if SYM is any recognized loop keyword."
  (and (symbolp sym)
       (let ((n (symbol-name sym)))
         (or (string= n "FOR") (string= n "AS")
             (string= n "WITH") (string= n "DO") (string= n "DOING")
             (string= n "COLLECT") (string= n "COLLECTING")
             (string= n "APPEND") (string= n "APPENDING")
             (string= n "NCONC") (string= n "NCONCING")
             (string= n "SUM") (string= n "SUMMING")
             (string= n "COUNT") (string= n "COUNTING")
             (string= n "MAXIMIZE") (string= n "MAXIMIZING")
             (string= n "MINIMIZE") (string= n "MINIMIZING")
             (string= n "WHILE") (string= n "UNTIL")
             (string= n "REPEAT")
             (string= n "ALWAYS") (string= n "NEVER") (string= n "THEREIS")
             (string= n "WHEN") (string= n "IF") (string= n "UNLESS")
             (string= n "RETURN")
             (string= n "NAMED") (string= n "INITIALLY") (string= n "FINALLY")
             (string= n "IN") (string= n "ON") (string= n "BY")
             (string= n "FROM") (string= n "DOWNFROM") (string= n "UPFROM")
             (string= n "TO") (string= n "BELOW") (string= n "ABOVE")
             (string= n "DOWNTO") (string= n "UPTO")
             (string= n "ACROSS") (string= n "THEN")
             (string= n "INTO") (string= n "BEING") (string= n "EACH")
             (string= n "THE") (string= n "OF") (string= n "USING")
             (string= n "HASH-KEY") (string= n "HASH-KEYS")
             (string= n "HASH-VALUE") (string= n "HASH-VALUES")
             (string= n "SYMBOL") (string= n "SYMBOLS")
             (string= n "PRESENT-SYMBOL") (string= n "PRESENT-SYMBOLS")
             (string= n "EXTERNAL-SYMBOL") (string= n "EXTERNAL-SYMBOLS")
             (string= n "AND") (string= n "ELSE") (string= n "END")))))

(defun %loop-simple-type-spec-p (x)
  "CLHS 6.1.1.7: a bare (no OF-TYPE) LOOP type-spec must be one of the
simple type specifiers FIXNUM, FLOAT, T or NIL."
  (and (symbolp x)
       (let ((n (symbol-name x)))
         (or (string= n "FIXNUM") (string= n "FLOAT")
             (string= n "T") (string= n "NIL")))))

(defun %loop-skip-type-spec (rest)
  "Consume an optional LOOP type-spec at the head of REST and return the
remaining list.  A type-spec is either OF-TYPE followed by a single
d-type-spec form, or a bare simple-type-spec (FIXNUM/FLOAT/T/NIL).  The
type is purely advisory here, so it is discarded once parsed."
  (cond ((null rest) rest)
        ((%loop-keyword-p (car rest) "OF-TYPE") (cddr rest))
        ((%loop-simple-type-spec-p (car rest)) (cdr rest))
        (t rest)))

(defun %loop-list-accum-p (kn)
  "True if accumulation kind KN builds a list (COLLECT/NCONC/APPEND)."
  (or (string= kn "COLLECT") (string= kn "COLLECTING")
      (string= kn "NCONC") (string= kn "NCONCING")
      (string= kn "APPEND") (string= kn "APPENDING")))

(defun %loop-accum-body (kn expr accum-var)
  "Generate the body form for accumulation kind KN.

List accumulators (COLLECT/NCONC/APPEND) all build the accumulator in
REVERSED order (newest element first) so that a single NREVERSE at loop
end yields the correct order.  This is what lets COLLECT, NCONC and
APPEND be freely mixed into the same accumulation (CLHS 6.1.3) — e.g.
`(loop ... if x nconc l else collect e)`.  COLLECT pushes one element;
NCONC reverse-splices the list destructively (NRECONC — the list may be
destroyed, like NCONC); APPEND reverse-copies it (REVAPPEND — no
destruction, like APPEND).  The finalizer (%loop-list-accum-p) emits the
matching NREVERSE."
  (cond
    ((or (string= kn "COLLECT") (string= kn "COLLECTING"))
     `(push ,expr ,accum-var))
    ((or (string= kn "SUM") (string= kn "SUMMING"))
     `(setq ,accum-var (+ ,accum-var ,expr)))
    ((or (string= kn "COUNT") (string= kn "COUNTING"))
     `(when ,expr (setq ,accum-var (+ ,accum-var 1))))
    ((or (string= kn "MAXIMIZE") (string= kn "MAXIMIZING"))
     (let ((tmp (gensym "V")))
       `(let ((,tmp ,expr))
          (when (or (null ,accum-var) (> ,tmp ,accum-var))
            (setq ,accum-var ,tmp)))))
    ((or (string= kn "MINIMIZE") (string= kn "MINIMIZING"))
     (let ((tmp (gensym "V")))
       `(let ((,tmp ,expr))
          (when (or (null ,accum-var) (< ,tmp ,accum-var))
            (setq ,accum-var ,tmp)))))
    ((or (string= kn "APPEND") (string= kn "APPENDING"))
     `(setq ,accum-var (revappend ,expr ,accum-var)))
    (t
     `(setq ,accum-var (nreconc ,expr ,accum-var)))))

(defun %loop-accum-keyword-p (sym)
  "Check if SYM is an accumulation keyword."
  (and (symbolp sym)
       (let ((n (symbol-name sym)))
         (or (string= n "COLLECT") (string= n "COLLECTING")
             (string= n "APPEND") (string= n "APPENDING")
             (string= n "NCONC") (string= n "NCONCING")
             (string= n "SUM") (string= n "SUMMING")
             (string= n "COUNT") (string= n "COUNTING")
             (string= n "MAXIMIZE") (string= n "MAXIMIZING")
             (string= n "MINIMIZE") (string= n "MINIMIZING")))))

(defun %expand-simple-loop (forms)
  "Expand simple (loop body...) into block/tagbody."
  (let ((tag (gensym "LOOP")))
    `(block nil
       (tagbody
          ,tag
          ,@forms
          (go ,tag)))))

(defun %loop-destructure-vars (pattern)
  "Extract all variable names from a destructuring pattern."
  (cond
    ((null pattern) nil)
    ((symbolp pattern) (list pattern))
    ((consp pattern)
     (append (%loop-destructure-vars (car pattern))
             (%loop-destructure-vars (cdr pattern))))
    (t nil)))

(defun %loop-destructure-assigns (pattern source)
  "Generate setq forms to destructure SOURCE into PATTERN variables."
  (cond
    ((null pattern) nil)
    ((symbolp pattern) (list `(setq ,pattern ,source)))
    ((consp pattern)
     (append (%loop-destructure-assigns (car pattern) `(car ,source))
             (%loop-destructure-assigns (cdr pattern) `(cdr ,source))))
    (t nil)))

(defun %loop-destructure-bindings (pattern source)
  "Generate (var init) binding forms to destructure SOURCE into PATTERN variables."
  (cond
    ((null pattern) nil)
    ((symbolp pattern) (list (list pattern source)))
    ((consp pattern)
     (append (%loop-destructure-bindings (car pattern) `(car ,source))
             (%loop-destructure-bindings (cdr pattern) `(cdr ,source))))
    (t nil)))

(defun %loop-all-simple-setq-p (forms)
  "True when every form in FORMS is a plain (SETQ symbol expr)."
  (every (lambda (f)
           (and (consp f) (eq (car f) 'setq)
                (consp (cdr f)) (symbolp (cadr f))
                (consp (cddr f)) (null (cdddr f))))
         forms))

(defun %loop-parallelize-setqs (forms)
  "Turn a list of (SETQ var expr) forms — the per-iteration steppers of a
group of AND-connected FOR clauses — into a single form that steps them in
PARALLEL (CLHS 6.1.2.1.4): every step expression is evaluated against the
pre-step values (captured in temporaries) before any variable is assigned.
Returns a one-element list holding that LET form."
  (let* ((temps   (mapcar (lambda (f) (declare (ignore f)) (gensym "PAR")) forms))
         (binds   (mapcar (lambda (tmp f) (list tmp (caddr f))) temps forms))
         (assigns (mapcar (lambda (tmp f) (list 'setq (cadr f) tmp)) temps forms)))
    (list (append (list 'let binds) assigns))))

(defun %loop-build-then-step (flag specs)
  "Build the preamble stepper for a group of FOR var = init THEN step clauses.
SPECS is a list of (var init-expr step-expr).  On the first iteration (FLAG
true) the variables are initialised in order; on subsequent iterations they
are stepped in PARALLEL — every step expression is read against the previous
values before any variable is assigned (CLHS 6.1.2.1.4).  A single-clause
group reduces to the ordinary sequential init-then-step."
  (let* ((inits (mapcar (lambda (s) (list 'setq (car s) (cadr s))) specs))
         (temps (mapcar (lambda (s) (declare (ignore s)) (gensym "PAR")) specs))
         (tbinds (mapcar (lambda (tmp s) (list tmp (caddr s))) temps specs))
         (tassign (mapcar (lambda (tmp s) (list 'setq (car s) tmp)) temps specs))
         (step-form (if (cdr specs)
                        (append (list 'let tbinds) tassign)   ; parallel
                        (list 'setq (car (car specs)) (caddr (car specs))))))
    `(if ,flag
         (progn ,@inits (setq ,flag nil))
         ,step-form)))

(defun %loop-parse-for (rest var sub-kw end-tag)
  "Parse a FOR/AS clause. Returns (new-rest bindings end-tests pre-body steps)."
  (cond
    ;; FOR var IN list [BY step-fn]
    ((%loop-keyword-p sub-kw "IN")
     (let ((list-expr (car rest))
           (iter-gs (gensym "ITER"))
           (by-fn nil))
       (setq rest (cdr rest))
       (when (and rest (%loop-keyword-p (car rest) "BY"))
         (setq rest (cdr rest))
         (setq by-fn (car rest))
         (setq rest (cdr rest)))
       (list rest
             (list (list iter-gs list-expr) (list var nil))
             (list `(when (endp ,iter-gs) (go ,end-tag)))
             (list `(setq ,var (car ,iter-gs)))
             (list (if by-fn
                       `(setq ,iter-gs (funcall ,by-fn ,iter-gs))
                       `(setq ,iter-gs (cdr ,iter-gs)))))))
    ;; FOR var ON list [BY step-fn]
    ((%loop-keyword-p sub-kw "ON")
     (let ((list-expr (car rest))
           (by-fn nil))
       (setq rest (cdr rest))
       (when (and rest (%loop-keyword-p (car rest) "BY"))
         (setq rest (cdr rest))
         (setq by-fn (car rest))
         (setq rest (cdr rest)))
       (list rest
             (list (list var list-expr))
             ;; CLHS 6.1.2.1.3 (for-as-on-list): the end of the list is tested
             ;; "as if by using atom" -- NOT endp.  This matters when the value
             ;; stepped over is not a proper list (e.g. a dotted list or, as
             ;; some library tests do, a non-list object): atom terminates the
             ;; loop with zero iterations, whereas endp would signal a
             ;; TYPE-ERROR.  (for-as-in-list, above, correctly uses endp.)
             (list `(when (atom ,var) (go ,end-tag)))
             nil
             (list (if by-fn
                       `(setq ,var (funcall ,by-fn ,var))
                       `(setq ,var (cdr ,var)))))))
    ;; FOR var ACROSS vector
    ((%loop-keyword-p sub-kw "ACROSS")
     (let ((vec-expr (car rest))
           (vec-gs (gensym "VEC"))
           (len-gs (gensym "LEN"))
           (idx-gs (gensym "IDX")))
       (setq rest (cdr rest))
       (list rest
             (list (list vec-gs vec-expr) (list len-gs `(length ,vec-gs))
                   (list idx-gs 0) (list var nil))
             (list `(when (>= ,idx-gs ,len-gs) (go ,end-tag)))
             (list `(setq ,var (elt ,vec-gs ,idx-gs)))
             (list `(setq ,idx-gs (+ ,idx-gs 1))))))
    ;; FOR var = expr [THEN step-expr]
    ((and (symbolp sub-kw) (string= (symbol-name sub-kw) "="))
     (let ((init-expr (car rest))
           (step-expr nil)
           (has-then nil))
       (setq rest (cdr rest))
       (when (and rest (%loop-keyword-p (car rest) "THEN"))
         (setq rest (cdr rest))
         (setq step-expr (car rest))
         (setq has-then t)
         (setq rest (cdr rest)))
       (if has-then
           ;; WITH THEN: first iteration uses init-expr, subsequent use
           ;; step-expr — the assignment happens in the PREAMBLE (before the
           ;; body).  We do NOT bake the if-flag form here; instead we hand
           ;; the (var init step) tuple back as the 6th result element so the
           ;; FOR/AND group handler can emit a single shared-flag stepper.
           ;; For a lone clause that stepper is the usual sequential if-flag;
           ;; for AND-connected clauses it steps them in PARALLEL
           ;; (CLHS 6.1.2.1.4).  Bind the variable to NIL up front.
           (list rest
                 (list (list var nil))
                 nil
                 nil
                 nil
                 (list var init-expr step-expr))   ; 6th elt: then-spec
           ;; WITHOUT THEN: re-evaluate expr each iteration
           ;; Assignment in preamble so variable is set before body runs
           (list rest
                 (list (list var nil))
                 (list `(setq ,var ,init-expr))
                 nil
                 nil))))
    ;; FOR var FROM/UPFROM/DOWNFROM start ...
    ((or (%loop-keyword-p sub-kw "FROM")
         (%loop-keyword-p sub-kw "UPFROM")
         (%loop-keyword-p sub-kw "DOWNFROM"))
     (let ((start-expr (car rest))
           (dir (if (%loop-keyword-p sub-kw "DOWNFROM") :down :up))
           (end-expr nil) (end-gs nil) (cmp-fn nil)
           (step-val 1))
       (setq rest (cdr rest))
       (block parse-num-opts
         (tagbody
          num-opt-next
            (when (null rest) (return-from parse-num-opts))
            (cond
              ((or (%loop-keyword-p (car rest) "TO")
                   (%loop-keyword-p (car rest) "UPTO"))
               (setq rest (cdr rest))
               (setq end-expr (car rest))
               (setq rest (cdr rest))
               (setq cmp-fn (if (eq dir :up) '> '<)))
              ((%loop-keyword-p (car rest) "DOWNTO")
               (setq rest (cdr rest))
               (setq end-expr (car rest))
               (setq rest (cdr rest))
               (setq dir :down)
               (setq cmp-fn '<))
              ((%loop-keyword-p (car rest) "BELOW")
               (setq rest (cdr rest))
               (setq end-expr (car rest))
               (setq rest (cdr rest))
               (setq cmp-fn '>=))
              ((%loop-keyword-p (car rest) "ABOVE")
               (setq rest (cdr rest))
               (setq end-expr (car rest))
               (setq rest (cdr rest))
               (setq dir :down)
               (setq cmp-fn '<=))
              ((%loop-keyword-p (car rest) "BY")
               (setq rest (cdr rest))
               (setq step-val (car rest))
               (setq rest (cdr rest)))
              (t (return-from parse-num-opts)))
            (go num-opt-next)))
       (let ((binds (list (list var start-expr)))
             (tests nil))
         (when end-expr
           (setq end-gs (gensym "END"))
           (push (list end-gs end-expr) binds)
           (setq tests (list `(when (,cmp-fn ,var ,end-gs) (go ,end-tag)))))
         (list rest binds tests nil
               (list (if (eq dir :down)
                         `(setq ,var (- ,var ,step-val))
                         `(setq ,var (+ ,var ,step-val))))))))
    ;; FOR var BEING {the|each} {hash-key[s]|hash-value[s]} {of|in} ht [using (...)]
    ;; FOR var BEING {the|each} {symbol[s]|present-symbol[s]|external-symbol[s]} {of|in} pkg
    ((%loop-keyword-p sub-kw "BEING")
     (let ((what nil)
           (using-var nil))
       ;; Skip optional the/each
       (when (and rest (symbolp (car rest))
                  (let ((n (symbol-name (car rest))))
                    (or (string= n "THE") (string= n "EACH"))))
         (setq rest (cdr rest)))
       ;; Parse iteration kind
       (when (null rest) (error "LOOP: missing BEING iteration kind"))
       (let ((n (if (symbolp (car rest)) (symbol-name (car rest)) "")))
         (cond
           ((or (string= n "HASH-KEY") (string= n "HASH-KEYS"))
            (setq what "HASH-KEYS"))
           ((or (string= n "HASH-VALUE") (string= n "HASH-VALUES"))
            (setq what "HASH-VALUES"))
           ((or (string= n "SYMBOL") (string= n "SYMBOLS"))
            (setq what "SYMBOLS"))
           ((or (string= n "PRESENT-SYMBOL") (string= n "PRESENT-SYMBOLS"))
            (setq what "PRESENT-SYMBOLS"))
           ((or (string= n "EXTERNAL-SYMBOL") (string= n "EXTERNAL-SYMBOLS"))
            (setq what "EXTERNAL-SYMBOLS"))
           (t (error "LOOP: unrecognized BEING type ~S" (car rest)))))
       (setq rest (cdr rest))
       ;; Skip of/in
       (when (and rest (symbolp (car rest))
                  (let ((n (symbol-name (car rest))))
                    (or (string= n "OF") (string= n "IN"))))
         (setq rest (cdr rest)))
       ;; Source expression
       (let ((src-expr (car rest)))
         (setq rest (cdr rest))
         ;; Check for USING clause (hash tables only)
         (when (and rest (%loop-keyword-p (car rest) "USING"))
           (setq rest (cdr rest))
           (let ((spec (car rest)))
             (setq rest (cdr rest))
             (setq using-var (cadr spec))))
         ;; Generate expansion
         (cond
           ;; Hash table iteration
           ((or (string= what "HASH-KEYS") (string= what "HASH-VALUES"))
            (let* ((iter-gs (gensym "ITER"))
                   (is-keys (string= what "HASH-KEYS"))
                   (binds (list (list iter-gs `(%hash-table-pairs ,src-expr))
                                (list var nil)))
                   (pre (list `(setq ,var (,(if is-keys 'caar 'cdar) ,iter-gs)))))
              (when using-var
                (setq binds (append binds (list (list using-var nil))))
                (setq pre (append pre
                                  (list `(setq ,using-var
                                               (,(if is-keys 'cdar 'caar) ,iter-gs))))))
              (list rest binds
                    (list `(when (endp ,iter-gs) (go ,end-tag)))
                    pre
                    (list `(setq ,iter-gs (cdr ,iter-gs))))))
           ;; Package symbol iteration
           (t
            (let* ((iter-gs (gensym "ITER"))
                   (fn (if (string= what "EXTERNAL-SYMBOLS")
                           '%package-external-symbols
                           '%package-symbols)))
              (list rest
                    (list (list iter-gs `(,fn (find-package ,src-expr)))
                          (list var nil))
                    (list `(when (endp ,iter-gs) (go ,end-tag)))
                    (list `(setq ,var (car ,iter-gs)))
                    (list `(setq ,iter-gs (cdr ,iter-gs))))))))))
    ;; FOR var BELOW limit — shorthand for FROM 0 BELOW limit
    ((%loop-keyword-p sub-kw "BELOW")
     (let ((end-expr (car rest))
           (end-gs (gensym "END")))
       (setq rest (cdr rest))
       (let ((step-val 1))
         (when (and rest (%loop-keyword-p (car rest) "BY"))
           (setq rest (cdr rest))
           (setq step-val (car rest))
           (setq rest (cdr rest)))
         (list rest
               (list (list var 0) (list end-gs end-expr))
               (list `(when (>= ,var ,end-gs) (go ,end-tag)))
               nil
               (list `(setq ,var (+ ,var ,step-val)))))))
    ;; FOR var ABOVE limit — shorthand for downward from some start
    ((%loop-keyword-p sub-kw "ABOVE")
     (let ((end-expr (car rest))
           (end-gs (gensym "END")))
       (setq rest (cdr rest))
       (let ((step-val 1))
         (when (and rest (%loop-keyword-p (car rest) "BY"))
           (setq rest (cdr rest))
           (setq step-val (car rest))
           (setq rest (cdr rest)))
         (list rest
               (list (list var 0) (list end-gs end-expr))
               (list `(when (<= ,var ,end-gs) (go ,end-tag)))
               nil
               (list `(setq ,var (- ,var ,step-val)))))))
    ;; FOR var TO/UPTO limit — shorthand for FROM 0 TO limit (inclusive)
    ;; Extension: ANSI LOOP (HyperSpec 6.1.2.1.1.2) requires FROM/UPFROM/DOWNFROM as the
    ;; mandatory start keyword; TO/UPTO/DOWNTO as the *first* keyword is an
    ;; implementation-defined extension (also accepted by SBCL and CCL).
    ((or (%loop-keyword-p sub-kw "TO")
         (%loop-keyword-p sub-kw "UPTO"))
     (let ((end-expr (car rest))
           (end-gs (gensym "END")))
       (setq rest (cdr rest))
       (let ((step-val 1))
         (when (and rest (%loop-keyword-p (car rest) "BY"))
           (setq rest (cdr rest))
           (setq step-val (car rest))
           (setq rest (cdr rest)))
         (list rest
               (list (list var 0) (list end-gs end-expr))
               (list `(when (> ,var ,end-gs) (go ,end-tag)))
               nil
               (list `(setq ,var (+ ,var ,step-val)))))))
    ;; FOR var DOWNTO limit — shorthand for FROM 0 DOWNTO limit (inclusive, downward)
    ;; Extension: same implementation-defined extension as TO/UPTO above.
    ((%loop-keyword-p sub-kw "DOWNTO")
     (let ((end-expr (car rest))
           (end-gs (gensym "END")))
       (setq rest (cdr rest))
       (let ((step-val 1))
         (when (and rest (%loop-keyword-p (car rest) "BY"))
           (setq rest (cdr rest))
           (setq step-val (car rest))
           (setq rest (cdr rest)))
         (list rest
               (list (list var 0) (list end-gs end-expr))
               (list `(when (< ,var ,end-gs) (go ,end-tag)))
               nil
               (list `(setq ,var (- ,var ,step-val)))))))
    ;; FOR var OF-TYPE type-spec <sub-clause> — skip type declaration, recurse
    ((%loop-keyword-p sub-kw "OF-TYPE")
     ;; rest = (type-spec real-sub-kw . rest-of-clause)
     ;; Skip the type-spec, delegate to real sub-clause
     (let ((real-sub-kw (cadr rest))
           (real-rest (cddr rest)))
       (%loop-parse-for real-rest var real-sub-kw end-tag)))
    (t
     ;; sub-kw might be an inline type declaration (e.g., FIXNUM in
     ;; "FOR I FIXNUM FROM 0").  Per CL spec, a type-spec can appear
     ;; between the variable and the sub-clause keyword.  Skip it and
     ;; use the next element as the real sub-keyword.
     (let ((next (car rest)))
       (if (and rest (symbolp next)
                (or (%loop-keyword-p next "IN")
                    (%loop-keyword-p next "ON")
                    (%loop-keyword-p next "ACROSS")
                    (%loop-keyword-p next "FROM")
                    (%loop-keyword-p next "UPFROM")
                    (%loop-keyword-p next "DOWNFROM")
                    (%loop-keyword-p next "TO")
                    (%loop-keyword-p next "UPTO")
                    (%loop-keyword-p next "DOWNTO")
                    (%loop-keyword-p next "BELOW")
                    (%loop-keyword-p next "ABOVE")
                    (%loop-keyword-p next "BEING")
                    (and (symbolp next) (string= (symbol-name next) "="))))
           (%loop-parse-for (cdr rest) var next end-tag)
           (error "LOOP: unrecognized FOR sub-clause ~S" sub-kw))))))

(defun %loop-parse-cond-subclause (sub rest block-name
                                       bindings into-vars default-accum
                                       result-form epilogue)
  "Parse one conditional sub-clause. Returns (form rest bindings into-vars
   default-accum result-form epilogue)."
  (let ((form nil))
    (cond
      ;; DO — consume forms until keyword
      ((or (%loop-keyword-p sub "DO") (%loop-keyword-p sub "DOING"))
       (let ((do-forms nil))
         (block consume-cond-do
           (tagbody
            cond-do-next
              (when (null rest) (return-from consume-cond-do))
              (when (%loop-keyword-sym-p (car rest)) (return-from consume-cond-do))
              (push (car rest) do-forms)
              (setq rest (cdr rest))
              (go cond-do-next)))
         (setq form `(progn ,@(nreverse do-forms)))))
      ;; RETURN
      ((%loop-keyword-p sub "RETURN")
       (setq form `(return-from ,block-name ,(car rest)))
       (setq rest (cdr rest)))
      ;; Accumulation
      ((%loop-accum-keyword-p sub)
       (let* ((kn (symbol-name sub))
              (is-list-accum (%loop-list-accum-p kn))
              (is-sum (or (string= kn "SUM") (string= kn "SUMMING")))
              (is-count (or (string= kn "COUNT") (string= kn "COUNTING")))
              (init-val (if (or is-sum is-count) 0 nil))
              (expr (car rest))
              (accum-var nil))
         (setq rest (cdr rest))
         (if (and rest (%loop-keyword-p (car rest) "INTO"))
             (progn
               (setq rest (cdr rest))
               (setq accum-var (car rest))
               (setq rest (cdr rest))
               ;; CLHS 6.1.3.1: INTO var may be followed by OF-TYPE type-spec.
               (when (and rest (%loop-keyword-p (car rest) "OF-TYPE"))
                 (setq rest (cddr rest)))
               (unless (member accum-var into-vars)
                 (push accum-var into-vars)
                 (push (list accum-var init-val) bindings)
                 (when is-list-accum
                   (push `(setq ,accum-var (nreverse ,accum-var)) epilogue))))
             (progn
               (unless default-accum
                 (setq default-accum (gensym "ACC"))
                 (push (list default-accum init-val) bindings)
                 (setq result-form (if is-list-accum `(nreverse ,default-accum)
                                       default-accum)))
               (setq accum-var default-accum)))
         (setq form (%loop-accum-body kn expr accum-var))))
      ;; Nested IF/WHEN/UNLESS as sub-clause (standard LOOP syntax)
      ((or (%loop-keyword-p sub "IF") (%loop-keyword-p sub "WHEN")
           (%loop-keyword-p sub "UNLESS"))
       (let* ((inner-test (car rest))
              (negate (%loop-keyword-p sub "UNLESS"))
              (then-forms nil)
              (else-forms nil))
         (setq rest (cdr rest))
         ;; Parse then-branch sub-clause(s) connected by AND
         (block parse-inner-then
           (tagbody
            inner-then-sub
              (let* ((r (%loop-parse-cond-subclause
                         (car rest) (cdr rest) block-name
                         bindings into-vars default-accum
                         result-form epilogue)))
                (push (car r) then-forms)
                (setq rest (cadr r))
                (setq bindings (caddr r))
                (setq into-vars (car (cdddr r)))
                (setq default-accum (cadr (cdddr r)))
                (setq result-form (caddr (cdddr r)))
                (setq epilogue (car (cdddr (cdddr r)))))
              (when (and rest (%loop-keyword-p (car rest) "AND"))
                (setq rest (cdr rest))
                (go inner-then-sub))))
         ;; Check for ELSE branch
         (when (and rest (%loop-keyword-p (car rest) "ELSE"))
           (setq rest (cdr rest))
           (block parse-inner-else
             (tagbody
              inner-else-sub
                (let* ((r (%loop-parse-cond-subclause
                           (car rest) (cdr rest) block-name
                           bindings into-vars default-accum
                           result-form epilogue)))
                  (push (car r) else-forms)
                  (setq rest (cadr r))
                  (setq bindings (caddr r))
                  (setq into-vars (car (cdddr r)))
                  (setq default-accum (cadr (cdddr r)))
                  (setq result-form (caddr (cdddr r)))
                  (setq epilogue (car (cdddr (cdddr r)))))
                (when (and rest (%loop-keyword-p (car rest) "AND"))
                  (setq rest (cdr rest))
                  (go inner-else-sub)))))
         ;; Consume optional END
         (when (and rest (%loop-keyword-p (car rest) "END"))
           (setq rest (cdr rest)))
         ;; Build the form
         (when negate (setq inner-test `(not ,inner-test)))
         (let ((then-body (if (cdr then-forms)
                              `(progn ,@(nreverse then-forms))
                              (car then-forms)))
               (else-body (when else-forms
                            (if (cdr else-forms)
                                `(progn ,@(nreverse else-forms))
                                (car else-forms)))))
           (setq form (if else-body
                          `(if ,inner-test ,then-body ,else-body)
                          `(when ,inner-test ,then-body))))))
      (t (error "LOOP: invalid WHEN/IF sub-clause ~S" sub)))
    (list form rest bindings into-vars default-accum result-form epilogue)))

(defun %expand-extended-loop (forms)
  "Expand extended loop with keywords into block/let*/tagbody."
  (let* ((rest forms)
         (block-name nil)
         (bindings nil)
         (preamble nil)
         (body nil)
         (steps nil)
         (epilogue nil)
         (finally-forms nil)
         (initially-forms nil)
         (result-form nil)
         (default-accum nil)
         (into-vars nil)
         (loop-tag (gensym "LOOP"))
         (end-tag (gensym "END")))
    ;; Parser loop
    (block parse-done
      (tagbody
       parse-next
         (when (null rest) (return-from parse-done))
         (let ((kw (car rest)))
           (setq rest (cdr rest))
           (cond
             ;; WHILE — termination test at the point where it appears (CLHS 6.1.4)
             ((%loop-keyword-p kw "WHILE")
              (push `(unless ,(car rest) (go ,end-tag)) body)
              (setq rest (cdr rest)))
             ;; UNTIL — termination test at the point where it appears (CLHS 6.1.4)
             ((%loop-keyword-p kw "UNTIL")
              (push `(when ,(car rest) (go ,end-tag)) body)
              (setq rest (cdr rest)))
             ;; DO / DOING
             ((or (%loop-keyword-p kw "DO") (%loop-keyword-p kw "DOING"))
              (block consume-do
                (tagbody
                 do-next
                   (when (null rest) (return-from consume-do))
                   (when (%loop-keyword-sym-p (car rest)) (return-from consume-do))
                   (push (car rest) body)
                   (setq rest (cdr rest))
                   (go do-next))))
             ;; REPEAT
             ((%loop-keyword-p kw "REPEAT")
              (let ((ctr (gensym "REP")))
                (push (list ctr (car rest)) bindings)
                (setq rest (cdr rest))
                (push `(when (<= ,ctr 0) (go ,end-tag)) preamble)
                (push `(setq ,ctr (- ,ctr 1)) steps)))
             ;; FOR / AS [var spec] { AND [var spec] }* — parallel iteration.
             ;; CLHS 6.1.2.1: AND introduces another variable whose binding,
             ;; end-test, and stepping happen in parallel with the preceding
             ;; FOR.  For our simple expansion model each sub-clause's
             ;; bindings / preamble / steps are merged at the same level,
             ;; which matches parallel semantics for the iteration forms we
             ;; support (IN, ON, FROM/TO/BY, =, = THEN).
             ((or (%loop-keyword-p kw "FOR") (%loop-keyword-p kw "AS"))
              (let ((grp-steps nil)       ; this AND-group's step forms (reversed)
                    (grp-then-specs nil)   ; (var init step) for = THEN clauses
                    (grp-count 0))
                (block parse-for-and
                  (tagbody
                   for-and-next
                     (let* ((raw-var (car rest))
                            (destructuring (consp raw-var))
                            (var (if destructuring (gensym "DVAR") raw-var))
                            ;; CLHS 6.1.2.1: an optional type-spec may follow
                            ;; the variable, e.g. (loop for i fixnum from 0 ...).
                            (after-var (%loop-skip-type-spec (cdr rest)))
                            (sub-kw (car after-var))
                            (r (%loop-parse-for (cdr after-var) var sub-kw end-tag))
                            (then-spec (nth 5 r)))
                       (setq rest (car r))
                       (setq grp-count (+ grp-count 1))
                       (dolist (b (cadr r)) (push b bindings))
                       (when destructuring
                         (dolist (v (%loop-destructure-vars raw-var))
                           (push (list v nil) bindings)))
                       (dolist (e (caddr r)) (push e preamble))
                       (dolist (p (car (cdddr r))) (push p preamble))
                       (when destructuring
                         (dolist (a (%loop-destructure-assigns raw-var var))
                           (push a preamble)))
                       (dolist (s (cadr (cdddr r))) (push s grp-steps))
                       (when then-spec (push then-spec grp-then-specs)))
                     (when (and rest (%loop-keyword-p (car rest) "AND"))
                       (setq rest (cdr rest))
                       (go for-and-next))))
                ;; CLHS 6.1.2.1.4: variables introduced by a single
                ;; FOR ... AND ... AND ... are stepped in PARALLEL — every step
                ;; expression must see pre-step values before any variable is set.
                ;;
                ;; Pure = THEN group: one shared first-iteration flag; parallel
                ;; step via let-temps in preamble (handled by %loop-build-then-step).
                ;;
                ;; Pure FROM/numeric group: all step forms go to `steps`, parallel
                ;; via let-temps when more than one stepper.
                ;;
                ;; Mixed group (= THEN + FROM in the same AND group): putting THEN
                ;; steps in preamble and FROM steps in `steps` violates CLHS 6.1.2.1.4
                ;; because FROM steps (in `steps`) run before the next preamble, so a
                ;; THEN step expression in preamble would see the already-incremented
                ;; FROM value.  Fix: emit only the first-iteration init for each = THEN
                ;; var in preamble; move ALL step forms (FROM + THEN) into `steps` as a
                ;; single parallel let-temp block.
                (setq grp-then-specs (nreverse grp-then-specs))
                (setq grp-steps (nreverse grp-steps))
                (cond
                  ((null grp-then-specs)
                   ;; Pure FROM/numeric group.
                   (if (and (> grp-count 1) (%loop-all-simple-setq-p grp-steps))
                       (dolist (s (%loop-parallelize-setqs grp-steps)) (push s steps))
                       (dolist (s grp-steps) (push s steps))))
                  ((= (length grp-then-specs) grp-count)
                   ;; Pure = THEN group.
                   (let ((flag (gensym "FIRST")))
                     (push (list flag t) bindings)
                     (push (%loop-build-then-step flag grp-then-specs) preamble)))
                  (t
                   ;; Mixed = THEN + FROM group: init only in preamble; all steps
                   ;; (FROM + THEN) combined into one parallel step in `steps`.
                   (dolist (spec grp-then-specs)
                     (let ((flag (gensym "FIRST")))
                       (push (list flag t) bindings)
                       (push `(when ,flag
                                (setq ,(car spec) ,(cadr spec))
                                (setq ,flag nil))
                             preamble)))
                   (let ((all-steps (append grp-steps
                                            (mapcar (lambda (spec)
                                                      `(setq ,(car spec) ,(caddr spec)))
                                                    grp-then-specs))))
                     (if (%loop-all-simple-setq-p all-steps)
                         (dolist (s (%loop-parallelize-setqs all-steps)) (push s steps))
                         (dolist (s all-steps) (push s steps))))))))
             ;; RETURN
             ((%loop-keyword-p kw "RETURN")
              (push `(return-from ,block-name ,(car rest)) body)
              (setq rest (cdr rest)))
             ;; Accumulation (unified)
             ((%loop-accum-keyword-p kw)
              (let* ((kn (symbol-name kw))
                     (is-list-accum (%loop-list-accum-p kn))
                     (is-sum (or (string= kn "SUM") (string= kn "SUMMING")))
                     (is-count (or (string= kn "COUNT") (string= kn "COUNTING")))
                     (init-val (if (or is-sum is-count) 0 nil))
                     (expr (car rest))
                     (accum-var nil))
                (setq rest (cdr rest))
                (if (and rest (%loop-keyword-p (car rest) "INTO"))
                    (progn
                      (setq rest (cdr rest))
                      (setq accum-var (car rest))
                      (setq rest (cdr rest))
                      ;; CLHS 6.1.3.1: accumulation clauses accept an
                      ;; optional OF-TYPE type-spec after INTO var.  We
                      ;; don't use the type for optimization — just
                      ;; consume it so the clause parses.
                      (when (and rest (%loop-keyword-p (car rest) "OF-TYPE"))
                        (setq rest (cddr rest)))
                      (unless (member accum-var into-vars)
                        (push accum-var into-vars)
                        (push (list accum-var init-val) bindings)
                        (when is-list-accum
                          (push `(setq ,accum-var (nreverse ,accum-var)) epilogue))))
                    (progn
                      (unless default-accum
                        (setq default-accum (gensym "ACC"))
                        (push (list default-accum init-val) bindings)
                        (setq result-form (if is-list-accum `(nreverse ,default-accum)
                                              default-accum)))
                      (setq accum-var default-accum)))
                (push (%loop-accum-body kn expr accum-var) body)))
             ;; NAMED
             ((%loop-keyword-p kw "NAMED")
              (setq block-name (car rest))
              (setq rest (cdr rest)))
             ;; WITH var [= expr] {AND var [= expr]}*
             ((%loop-keyword-p kw "WITH")
              (block parse-with
                (tagbody
                 with-next
                   (let* ((raw-wvar (car rest))
                          (destructuring-w (consp raw-wvar))
                          (wvar (if destructuring-w (gensym "WDVAR") raw-wvar)))
                     (setq rest (cdr rest))
                     ;; CLHS 6.1.2.4: skip an optional type-spec
                     ;; (OF-TYPE ... or a bare FIXNUM/FLOAT/T/NIL) such as
                     ;; (loop with noctets fixnum = 0 ...).
                     (setq rest (%loop-skip-type-spec rest))
                     (if (and rest (symbolp (car rest))
                              (string= (symbol-name (car rest)) "="))
                         (progn
                           (setq rest (cdr rest))
                           (push (list wvar (car rest)) bindings)
                           (setq rest (cdr rest)))
                         (push (list wvar nil) bindings))
                     (when destructuring-w
                       (dolist (b (%loop-destructure-bindings raw-wvar wvar))
                         (push b bindings))))
                   (when (and rest (%loop-keyword-p (car rest) "AND"))
                     (setq rest (cdr rest))
                     (go with-next)))))
             ;; INITIALLY
             ((%loop-keyword-p kw "INITIALLY")
              (block consume-ini
                (tagbody
                 ini-next
                   (when (null rest) (return-from consume-ini))
                   (when (%loop-keyword-sym-p (car rest)) (return-from consume-ini))
                   (push (car rest) initially-forms)
                   (setq rest (cdr rest))
                   (go ini-next))))
             ;; FINALLY
             ((%loop-keyword-p kw "FINALLY")
              (block consume-fin
                (tagbody
                 fin-next
                   (when (null rest) (return-from consume-fin))
                   (when (%loop-keyword-sym-p (car rest)) (return-from consume-fin))
                   (push (car rest) finally-forms)
                   (setq rest (cdr rest))
                   (go fin-next))))
             ;; ALWAYS
             ((%loop-keyword-p kw "ALWAYS")
              (push `(unless ,(car rest) (return-from ,block-name nil)) body)
              (setq rest (cdr rest))
              (unless result-form (setq result-form t)))
             ;; NEVER
             ((%loop-keyword-p kw "NEVER")
              (push `(when ,(car rest) (return-from ,block-name nil)) body)
              (setq rest (cdr rest))
              (unless result-form (setq result-form t)))
             ;; THEREIS
             ((%loop-keyword-p kw "THEREIS")
              (let ((tmp (gensym "V")))
                (push `(let ((,tmp ,(car rest)))
                         (when ,tmp (return-from ,block-name ,tmp)))
                      body)
                (setq rest (cdr rest))))
             ;; WHEN / IF / UNLESS — conditional with sub-clauses
             ;; Handles flat :when ... :else :when ... chains iteratively
             ((or (%loop-keyword-p kw "WHEN") (%loop-keyword-p kw "IF")
                  (%loop-keyword-p kw "UNLESS"))
              (let ((cond-clauses nil)  ;; list of (test . then-forms) -- built in reverse
                    (final-else nil)
                    (cur-test (car rest))
                    (cur-negate (%loop-keyword-p kw "UNLESS"))
                    (cur-then nil)
                    (it-var (gensym "IT"))   ;; gensym for LOOP IT variable
                    (it-raw-test (car rest))) ;; save raw test before negation
                (setq rest (cdr rest))
                (block parse-cond-chain
                  (tagbody
                   parse-cond-sub
                   ;; Parse one sub-clause
                     (let* ((r (%loop-parse-cond-subclause
                                (car rest) (cdr rest) block-name
                                bindings into-vars default-accum
                                result-form epilogue)))
                       (push (car r) cur-then)
                       (setq rest (cadr r))
                       (setq bindings (caddr r))
                       (setq into-vars (car (cdddr r)))
                       (setq default-accum (cadr (cdddr r)))
                       (setq result-form (caddr (cdddr r)))
                       (setq epilogue (car (cdddr (cdddr r)))))
                     (cond
                       ;; AND — more sub-clauses for same branch
                       ((and rest (%loop-keyword-p (car rest) "AND"))
                        (setq rest (cdr rest))
                        (go parse-cond-sub))
                       ;; ELSE followed by WHEN/IF/UNLESS — new cond clause (iterative)
                       ((and rest (%loop-keyword-p (car rest) "ELSE")
                             (cdr rest)
                             (or (%loop-keyword-p (cadr rest) "WHEN")
                                 (%loop-keyword-p (cadr rest) "IF")
                                 (%loop-keyword-p (cadr rest) "UNLESS")))
                        ;; Save current clause
                        (when cur-negate (setq cur-test `(not ,cur-test)))
                        (push (cons cur-test (nreverse cur-then)) cond-clauses)
                        ;; Start new clause
                        (setq rest (cdr rest))  ;; skip :else
                        (setq cur-negate (%loop-keyword-p (car rest) "UNLESS"))
                        (setq rest (cdr rest))  ;; skip :when/:if/:unless
                        (setq cur-test (car rest))
                        (setq rest (cdr rest))  ;; skip test-expr
                        (setq cur-then nil)
                        (go parse-cond-sub))
                       ;; ELSE followed by non-conditional — final else branch
                       ((and rest (%loop-keyword-p (car rest) "ELSE"))
                        (setq rest (cdr rest))
                        ;; Save current clause
                        (when cur-negate (setq cur-test `(not ,cur-test)))
                        (push (cons cur-test (nreverse cur-then)) cond-clauses)
                        ;; Parse else sub-clauses
                        (setq cur-then nil)
                        (block parse-final-else
                          (tagbody
                           parse-else-sub
                             (let* ((r (%loop-parse-cond-subclause
                                        (car rest) (cdr rest) block-name
                                        bindings into-vars default-accum
                                        result-form epilogue)))
                               (push (car r) final-else)
                               (setq rest (cadr r))
                               (setq bindings (caddr r))
                               (setq into-vars (car (cdddr r)))
                               (setq default-accum (cadr (cdddr r)))
                               (setq result-form (caddr (cdddr r)))
                               (setq epilogue (car (cdddr (cdddr r)))))
                             (when (and rest (%loop-keyword-p (car rest) "AND"))
                               (setq rest (cdr rest))
                               (go parse-else-sub))))
                        (when (and rest (%loop-keyword-p (car rest) "END"))
                          (setq rest (cdr rest))))
                       ;; END — done
                       ((and rest (%loop-keyword-p (car rest) "END"))
                        (setq rest (cdr rest))
                        ;; Save current clause
                        (when cur-negate (setq cur-test `(not ,cur-test)))
                        (push (cons cur-test (nreverse cur-then)) cond-clauses))
                       ;; No more conditional tokens — done
                       (t
                        (when cur-negate (setq cur-test `(not ,cur-test)))
                        (push (cons cur-test (nreverse cur-then)) cond-clauses)))))
                ;; Build nested if/else from cond-clauses (reverse order) + final-else
                ;; Bind IT to the when-test value per CL spec (LOOP IT variable).
                ;; IT refers to the value of the test-form; we bind IT first, then
                ;; use it as the condition to avoid double evaluation.
                (let ((result (if final-else
                                  `(progn ,@(nreverse final-else))
                                  nil)))
                  (dolist (clause cond-clauses)
                    (let ((test (car clause))
                          (forms (cdr clause)))
                      (if result
                          (setq result `(if ,test (progn ,@forms) ,result))
                          (setq result `(when ,test ,@forms)))))
                  ;; Bind IT to the when-test value per CL spec (LOOP IT
                  ;; variable).  We use a gensym and substitute any reference
                  ;; to the symbol IT (by name) in the body forms.
                  (labels ((%subst-it (form)
                             (cond
                               ((and (symbolp form)
                                     (string= (symbol-name form) "IT"))
                                it-var)
                               ((consp form)
                                (cons (%subst-it (car form))
                                      (%subst-it (cdr form))))
                               (t form))))
                    (if (and (= (length cond-clauses) 1) (null final-else))
                        (let ((forms (%subst-it (cdar cond-clauses))))
                          (push `(let ((,it-var ,it-raw-test))
                                   ,(if cur-negate
                                        `(unless ,it-var ,@forms)
                                        `(when ,it-var ,@forms)))
                                body))
                        ;; Multi-clause: substitute IT and wrap
                        (push `(let ((,it-var ,it-raw-test))
                                 ,(%subst-it result))
                              body))))))
             (t
              (error "LOOP: unrecognized clause ~S" kw))))
         (go parse-next)))
    ;; Build the expansion
    `(block ,block-name
       (let* ,(nreverse bindings)
         ,@(nreverse initially-forms)
         (macrolet ((loop-finish () (list 'go ',end-tag)))
           (tagbody
              ,loop-tag
              ,@(nreverse preamble)
              ,@(nreverse body)
              ,@(nreverse steps)
              (go ,loop-tag)
              ,end-tag))
         ,@(nreverse epilogue)
         ,@(nreverse finally-forms)
         ,result-form))))

(defmacro loop (&rest forms)
  "CL LOOP macro -- supports simple and extended forms."
  (if (or (null forms)
          (%loop-keyword-sym-p (car forms)))
      ;; Extended loop (starts with keyword or is empty)
      (%expand-extended-loop forms)
      ;; Simple loop (body forms only)
      (%expand-simple-loop forms)))
