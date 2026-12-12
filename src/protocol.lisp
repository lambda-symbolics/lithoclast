(in-package #:lithoclast)

(-> request-line (stream) (or string null (eql :oversized)))
(defun request-line (in)
  "Read up to 4096 characters from IN. Discard the rest of an oversized request."
  (let ((buffer (make-string 4096)) (size 0))
    (loop for ch = (read-char in nil nil)
          until (or (null ch) (char= ch #\Newline)) do
            (when (< size (length buffer)) (setf (char buffer size) ch))
            (incf size)
          finally (return (cond ((> size (length buffer))
                                 :oversized)
                                ((or ch (plusp size))
                                 (subseq buffer 0 size)))))))

(-> request-text (t) string)
(defun request-text (line)
  "Return the model input for a request. Preserve nested operation forms as text."
  (unless (stringp line) (error 'invalid-request))
  (let ((i 0) (n (length line)))
    (labels ((peek () (and (< i n) (char line i)))

             (take (ch)
               (when (eql ch (peek)) (incf i)))

             (spacep (c) (member c '(#\Space #\Tab #\Return)))

             (skip () (loop while (spacep (peek)) do (incf i)))

             (expect (ch) (unless (take ch) (error 'invalid-request)) (skip))

             (field (name)
               (let ((end (+ i (length name))))
                 (unless (and (< end n) (string-equal name line :start2 i :end2 end)
                              (spacep (char line end)))
                   (error 'invalid-request))
                 (setf i end)
                 (skip)))

             (quoted ()
               (unless (take #\") (error 'invalid-request))
               (with-output-to-string (out)
                 (loop until (take #\") do
                   (take #\\)
                   (write-char (or (peek) (error 'invalid-request)) out)
                   (incf i))))

             (form (depth)
               (when (> depth 32) (error 'invalid-request))
               (cond ((take #\()
                      (skip)
                      (loop until (take #\)) do (form (1+ depth)) (skip)))
                     ((eql (peek) #\")
                      (quoted))
                     ((take #\')
                      (skip) (form (1+ depth)))
                     (t
                      (let ((start i))
                        (loop while (and (peek) (or (alphanumericp (peek))
                                                    (find (peek) "-+*/._:$%&!?=<>")))
                              do (incf i))
                        (when (= i start) (error 'invalid-request)))))))
      (skip)
      (expect #\()
      (field ":operation")
      (let* ((start  i)
             (action (if (eql (peek) #\() (progn (form 1) (subseq line start i)) (quoted))))
        (unless (find-if-not #'spacep action) (error 'invalid-request))
        (skip)
        (unless (eql (peek) #\))
          (field ":context")
          (setf action (concatenate 'string action " | " (quoted)))
          (skip))
        (expect #\))
        (unless (= i n) (error 'invalid-request))
        action))))

(-> reply (stream real) null)
(defun reply (out margin)
  "Write the decision and the signed margin to OUT as one property list."
  (let ((*print-pretty* nil) (*print-case* :downcase))
    (write (list :decision (decision margin) :margin margin) :stream out)
    (terpri out)))
