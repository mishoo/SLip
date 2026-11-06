(in-package :sl-user)

(defmacro with-reader ((r) &body body)
  `(let ((eof-value (funcall ,r :eof-value))
         (list-end %:+done-list+)
         (dot-token %:+dot-symbol+))
     ;; a lot more functions are exposed by the reader, but this is just an
     ;; example..
     (labels ((read-token (&optional end-list allow-eof)
                ((funcall ,r :read-token) nil end-list allow-eof))
              (peek ()
                ((funcall ,r :peek-char)))
              (next ()
                ((funcall ,r :read-char)))
              (skip-ws ()
                ((funcall ,r :skip-whitespace))))
       ,@body)))

(defun read-vector (r)
  (let ((tok nil)
        (elements nil)
        (segments nil))
    (with-reader (r)
      (tagbody
       $next
         (setf tok (read-token #\]))
         (cond
           ((eq tok list-end)
            (go $end))
           ((or (eq tok dot-token)
                (and (symbolp tok)
                     (string= "..." (symbol-name tok))))
            (when elements
              (push `(vector ,@(nreverse elements)) segments))
            (setf elements nil)
            (push (read-token) segments)
            (go $next))
           (t
            (push tok elements)
            (go $next)))
       $end)
      (when elements
        (push `(vector ,@(nreverse elements)) segments))
      (setf segments (nreverse segments))
      (cond
        ((null segments)
         `(%:vector))
        ((cdr segments)
         `(%:vector-concat ,@segments))
        (t
         (car segments))))))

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
       (read-vector r))
      (t
       ;; put it back and decline, so the standard reader can take over.
       ((funcall r :unread-char) ch)
       (values '#:irrelevant t)))))

(setf (gethash #\# *read-table*) #'hash-additions)
(setf (gethash #\[ *read-table*) #'read-vector)
(setf (gethash #\✱ *read-table*)
      (lambda (r)
        (let* ((stream (funcall r :stream))
               (form (read stream t nil t)))
          `(let ((val ,form))
             (format *trace-output* "LOG: ~S~%" val)
             val))))

(format t "~S~%" #{:foo 1 #| comment
                           yeah |#
                   :bar 2
                   :baz ;; ignore
                   'the-baz})

(format t "~S~%" #[ #\a #\b
                   ;; comment
                   #\c pi ])

(format t "~S~%" [ #\a #\b
                  ;; comment
                  #\c pi ])

(format t "~S~%"
        [1 2 3 . #1=[4 5 6] 'a 'b 'c ... [7 8 9] . #1# 'foo 'bar])
