(in-package :sl)

(export '(peek-char read-char read-line write-char write-string write-line
          unread-char read read-from-string read-delimited-list
          peek-byte read-byte read-sequence write-sequence
          with-input-from-string file-position finish-output stream-error
          stream-error-stream end-of-file close))

(defpackage :sl-stream
  (:use :sl :%)
  (:export #:open-url)
  (:import-from :sl #:with-collectors))

(in-package :sl-stream)

(define-condition stream-error (error)
  ((stream :initarg :stream :reader stream-error-stream)))

(define-condition reader-error (stream-error simple-condition)
  ())

(define-condition end-of-file (stream-error) ())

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
  (let* ((reader (maybe-recursive-reader input-stream recursive-p)))
    (loop for tok = (if recursive-p
                        ((funcall reader :read-token) nil end-char)
                        (cdr ((funcall reader :read-toplevel) end-char)))
          until (eq tok %:+done-list+)
          when (eq tok %:+dot-symbol+) do (error "DOT not allowed in READ-DELIMITED-LIST")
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

(defun open-url (url &key binary headers method body)
  (%:%http-request url binary headers method body))

(defun finish-output (&optional (output-stream *standard-output*))
  ;; XXX: implement this.
  )

(defun close (stream &key abort)
  (check-type stream stream)
  (%:%stream-close stream))
