(in-package :sl)

(export '(peek-char read-char read-line write-char write-string write-line
          unread-char read read-from-string read-delimited-list peek-byte
          read-byte read-sequence write-sequence with-input-from-string
          file-position finish-output stream-error stream-error-stream
          stream-error-line stream-error-column stream-error-position
          end-of-file close copy-readtable make-dispatch-macro-character
          set-dispatch-macro-character get-dispatch-macro-character
          set-macro-character get-macro-character reader-error))

(defpackage :sl-stream
  (:use :sl :%)
  (:export #:open-url)
  (:import-from :sl #:with-collectors))

(in-package :sl-stream)

(define-condition stream-error (error)
  ((stream :initarg :stream :reader stream-error-stream)
   (line :initarg :line :reader stream-error-line)
   (column :initarg :column :reader stream-error-column)
   (position :initarg :position :reader stream-error-position)))

(defmethod initialize-instance :after ((e stream-error) &key)
  (with-slots (stream) e
    (unless (slot-boundp e 'line)
      (setf (slot-value e 'line) (%stream-line stream)))
    (unless (slot-boundp e 'column)
      (setf (slot-value e 'column) (%stream-col stream)))
    (unless (slot-boundp e 'position)
      (setf (slot-value e 'position) (%stream-pos stream)))))

(define-condition reader-error (stream-error simple-condition) ())

(define-condition end-of-file (stream-error) ())

(define-condition reader-end-of-file (end-of-file simple-condition) ())

(defmacro with-input-from-string ((var str) &body body)
  `(let ((,var (%make-text-memory-input-stream ,str)))
     ,@body))

(defun read-char (&optional (input-stream *standard-input*)
                            (eof-error-p t)
                            eof-value
                            recursive-p)
  (declare (ignore recursive-p))
  (check-type input-stream text-input-stream)
  (let ((val (%stream-next input-stream)))
    (or val
        (if eof-error-p
            (error 'end-of-file :stream input-stream)
            eof-value))))

(defun unread-char (character &optional (input-stream *standard-input*))
  (check-type character character)
  (check-type input-stream text-input-stream)
  (%stream-unread input-stream character))

(defun peek-char (&optional peek-type
                            (input-stream *standard-input*)
                            (eof-error-p t)
                            eof-value
                            recursive-p)
  (declare (ignore recursive-p))
  (check-type input-stream text-input-stream)
  (let ((val (if peek-type
                 (loop with test = (if (eq t peek-type) #'%:whitespacep
                                       (lambda (ch)
                                         (not (eq ch peek-type))))
                       for ch = (%stream-peek input-stream)
                       while (and ch (funcall test ch))
                       do (%stream-next input-stream)
                       finally (return ch))
                 (%stream-peek input-stream))))
    (or val
        (if eof-error-p
            (error 'end-of-file :stream input-stream)
            eof-value))))

(defun read-line (&optional (input-stream *standard-input*)
                            (eof-error-p t)
                            eof-value
                            recursive-p)
  (declare (ignore recursive-p))
  (check-type input-stream text-input-stream)
  (let* ((eof nil)
         (line (with-output-to-string (out)
                 (loop for ch = (%stream-next input-stream)
                       unless ch do (progn
                                      (setf eof t)
                                      (return nil))
                       until (eq #\Newline ch)
                       do (%stream-put out ch)))))
    (if (and eof (zerop (length line)))
        (if eof-error-p
            (error 'end-of-file :stream input-stream)
            (values eof-value t))
        (values line eof))))

(defun write-char (char &optional (output-stream *standard-output*))
  (check-type char char)
  (check-type output-stream text-output-stream)
  (%stream-put output-stream char))

(defun write-string (string &optional (output-stream *standard-output*)
                            &key (start 0) end)
  (when (eq output-stream t)
    (setq output-stream *standard-output*))
  (check-type string string)
  (check-type output-stream text-output-stream)
  (cond
    (end
     (%stream-put output-stream (%:substr string start (- end start))))
    ((not (zerop start))
     (%stream-put output-stream (%:substr string start)))
    (t
     (%stream-put output-stream string)))
  string)

(defun write-line (string &optional (output-stream *standard-output*)
                          &rest args)
  (when (eq output-stream t)
    (setq output-stream *standard-output*))
  (apply #'write-string string output-stream args)
  (%stream-put output-stream #\Newline)
  string)

(defun file-position (stream &optional position)
  (check-type stream stream)
  (check-type position (or null (integer 0 *)))
  (%stream-pos stream position))

(defun open-url (url &key binary headers method body)
  (%:%http-request url binary headers method body))

(defun finish-output (&optional (output-stream *standard-output*))
  ;; XXX: implement this.
  )

(defun close (stream &key abort)
  (check-type stream stream)
  (%:%stream-close stream))

;;;; reader

(defun copy-readtable (&optional (from *readtable*) to)
  (when to
    (error "TODO: second argument to COPY-READTABLE not supported"))
  (%:hash-copy from))

(defun maybe-recursive-reader (stream recursive-p)
  (cond
    (recursive-p
     (unless (and (boundp '%:*current-reader*)
                  (eq stream (funcall %:*current-reader* :stream)))
       (error 'reader-error
              :stream stream
              :format-control "RECURSIVE-P used but no reader is in progress for this stream"))
     %:*current-reader*)
    (t
     (%:lisp-reader stream))))

(defun read (&optional (input-stream *standard-input*) (eof-error-p t) eof-value recursive-p)
  (when (eq input-stream t)
    (setf input-stream *standard-input*))
  (check-type input-stream text-input-stream)
  (let* ((reader (maybe-recursive-reader input-stream recursive-p))
         (local-eof (funcall reader :eof-value))
         (token (if recursive-p
                    ((funcall reader :read-token) nil nil t)
                    (cdr (funcall reader :toplevel)))))
    (cond
      ((eq token local-eof)
       (when eof-error-p
         (error 'end-of-file :stream input-stream))
       eof-value)
      (t
       token))))

(defun read-delimited-list (end-char &optional (input-stream *standard-input*) recursive-p)
  (when (eq input-stream t)
    (setf input-stream *standard-input*))
  (check-type input-stream text-input-stream)
  (let* ((reader (maybe-recursive-reader input-stream recursive-p))
         (read-token (if recursive-p
                         (lambda ()
                           ((funcall reader :read-token) nil end-char))
                         (lambda ()
                           (cdr ((funcall reader :read-toplevel) end-char))))))
    (loop for tok = (funcall read-token)
          until (eq tok %:+done-list+)
          when (eq tok %:+dot-symbol+)
          do (error 'reader-error
                    :stream input-stream
                    :format-control "DOT not allowed in READ-DELIMITED-LIST")
          else collect tok)))

(defun read-from-string (string &optional (eof-error-p t) eof-value &key (start 0) end)
  (check-type string string)
  (when (plusp start)
    (setf string (%:substr string start (when end (- end start)))))
  (with-input-from-string (input string)
    (let* ((reader (%:lisp-reader input))
           (local-eof (funcall reader :eof-value))
           (token (cdr (funcall reader :toplevel))))
      (cond
        ((eq token local-eof)
         (when eof-error-p
           (error 'end-of-file :stream input))
         eof-value)
        (t
         (values token (+ start (funcall reader :pos))))))))

(defun %make-dispatcher (char readtable)
  (let ((subchars (make-hash)))
    ;; install a custom reader that...
    (setf (gethash char *readtable*)
          (lambda (r)
            ;; ... checks if a reader for the subchar is defined
            (let* ((arg ((funcall r :read-integer)))
                   (ch ((funcall r :read-char)))
                   (reader (gethash ch subchars)))
              (cond
                (reader
                 ;; in which case it calls it, as per ANSI, passing the
                 ;; stream, the subchar and the “infix argument” (if any)
                 (funcall reader (funcall r :stream) ch arg))
                (t
                 ;; otherwise put the char back into the stream and decline;
                 ;; this way the standard reader will take over.
                 ((funcall r :unread-char) ch)
                 ((funcall r :set-argument) arg)
                 (values nil t))))))
    (lambda (what &rest args)
      (case what
        (:set
         ;; XXX: should probably warn if already defined, because we're gonna
         ;; destroy all of it.
         (destructuring-bind (subchar reader) args
           (setf (gethash subchar subchars) reader)))
        (:get
         (destructuring-bind (subchar) args
           (gethash subchar subchars)))))))

(defun maybe-terminating-char (char non-terminating-p &optional (readtable *readtable*))
  (let ((terminators (gethash :terminating readtable)))
    (cond
      (non-terminating-p
       (setf (gethash :terminating readtable)
             (remove char terminators)))
      ((not (member char terminators))
       (setf (gethash :terminating readtable)
             (cons char terminators))))))

(defun make-dispatch-macro-character (char &optional non-terminating-p (readtable *readtable*))
  (let ((dispatchers (gethash :dispatchers readtable)))
    (unless dispatchers
      (setf dispatchers (setf (gethash :dispatchers readtable)
                              (make-hash-table))))
    (maybe-terminating-char char non-terminating-p readtable)
    (setf (gethash char dispatchers)
          (%make-dispatcher char readtable))))

(defun set-dispatch-macro-character (char subchar reader &optional (readtable *readtable*))
  (let* ((dispatchers (gethash :dispatchers readtable))
         (dsp (and dispatchers (gethash char dispatchers))))
    (when (digit-char-p subchar)
      (error "Dispatch macro subchar cannot be a digit: ~S~S" char subchar))
    (unless dsp
      (error "Character ~S is not a dispatch macro character" char))
    (funcall dsp :set subchar reader)))

(defun get-dispatch-macro-character (char subchar &optional (readtable *readtable*))
  (let* ((dispatchers (gethash :dispatchers readtable))
         (dsp (and dispatchers (gethash char dispatchers))))
    (when dsp (funcall dsp :get subchar))))

(defun set-macro-character (char reader &optional non-terminating-p (readtable *readtable*))
  (maybe-terminating-char char non-terminating-p readtable)
  (setf (gethash char readtable)
        (lambda (r)
          (funcall reader (funcall r :stream) char))))

(defun get-macro-character (char &optional (readtable *readtable*))
  (gethash char readtable))
