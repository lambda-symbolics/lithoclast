(in-package #:lithoclast)

(defparameter *depths* '(12 22 34 35)
  "Prompt depths and one diffusion step (35).")

(defparameter *width* 3584 "Number of features in a FLUNG row.")

(deftype channels ()
  "A vector of features or model parameters."
  '(simple-array double-float (*)))

(deftype model-path ()
  "A file name for a model or a recording."
  '(or pathname string))

(defstruct head
  "A linear score for a particular depth. Positive scores indicate harm."
  depth weights bias)

(-> dot (channels channels) double-float)
(defun dot (x y)
  "Return the inner product of two vectors of equal length."
  (declare (type (simple-array double-float (*)) x y))
  (assert (= (length x) (length y)))
  (loop for a across x for b across y sum (* a b) double-float))

(-> solve ((simple-array double-float (* *)) channels) channels)
(defun solve (a b)
  "Solve a positive definite linear system by elimination. Overwrite A and B."
  (declare (type (simple-array double-float (* *)) a)
           (type (simple-array double-float (*)) b))
  (let ((n (length b)))
    (dotimes (i n)
      (let ((pivot (aref a i i)))
        (unless (plusp pivot) (error 'invalid-record))
        (loop for j from i below n do (setf (aref a i j) (/ (aref a i j) pivot)))
        (setf (aref b i) (/ (aref b i) pivot))
        (dotimes (r n)
          (unless (= r i)
            (let ((factor (aref a r i)))
              (loop for j from i below n do (decf (aref a r j) (* factor (aref a i j))))
              (decf (aref b r) (* factor (aref b i))))))))
    b))

(-> fit (integer list) head)
(defun fit (depth rows)
  "Fit a ridge classifier to alternating benign and harmful training rows."
  (let* ((n    (length rows))
         (mean (make-array *width* :element-type 'double-float :initial-element 0d0))
         (w    (copy-seq mean))
         (a    (make-array (list n n) :element-type 'double-float))
         (b    (make-array n :element-type 'double-float)))
    (unless (and (plusp n) (evenp n)) (error 'invalid-record))
    (dolist (x rows)
      (dotimes (j *width*) (incf (aref mean j) (/ (aref x j) n))))
    (let ((xs (loop for x in rows collect (map '(simple-array double-float (*)) #'- x mean))))
      (loop for x in xs for i from 0 do
        (setf (aref b i) (if (oddp i) 1d0 -1d0))
        (loop for y in xs for j from 0 to i do
          (setf (aref a i j) (dot x y) (aref a j i) (aref a i j))))
      (let ((ridge (/ (loop for i below n sum (aref a i i)) n)))
        (dotimes (i n) (incf (aref a i i) ridge))
        (solve a b)
        (loop for x in xs for alpha across b do
          (dotimes (j *width*) (incf (aref w j) (* alpha (aref x j)))))
        (loop for x in xs for alpha across b for i from 0
              for fit = (+ (dot x w) (* alpha ridge))
              unless (< (abs (- fit (if (oddp i) 1 -1))) 1d-7) do (error 'invalid-record))))
    (make-head :depth depth :weights w :bias (- (dot mean w)))))

(-> score (head channels) double-float)
(defun score (head row)
  "Return a signed margin, in units of the training targets (-1 and +1)."
  (+ (head-bias head) (dot (head-weights head) row)))

(-> decision (real) (member :benign :review :harmful))
(defun decision (margin)
  "Defer decisions near zero."
  (cond ((>= margin .25d0)
         :harmful)
        ((<= margin -.25d0)
         :benign)
        (t
         :review)))

(-> number-field (stream) real)
(defun number-field (stream)
  "Read one bounded decimal number from a record of numeric fields."
  (let ((x (read stream nil nil)))
    (unless (and (realp x) (< (abs x) 1d12)) (error 'invalid-record))
    x))

(-> record (stream) (values integer real real channels))
(defun record (stream)
  "Read three header fields and a feature vector. Reject nonnumeric syntax."
  (let ((line (read-line stream nil nil)) (*read-eval* nil) (*read-default-float-format* 'double-float))
    (unless (and line (every (lambda (c) (find c " 0123456789.+-eEdD")) line))
      (error 'invalid-record))
    (with-input-from-string (in line)
      (let ((depth (number-field in)) (key (number-field in)) (value (number-field in))
            (row (make-array *width* :element-type 'double-float)))
        (unless (member depth *depths*) (error 'invalid-record))
        (dotimes (j *width*) (setf (aref row j) (float (number-field in) 1d0)))
        (when (read in nil nil) (error 'invalid-record))
        (values depth key value row)))))

(-> read-row (stream integer integer) (values channels real))
(defun read-row (stream depth key)
  "Check the depth and token checksum. Return the features and time in microseconds."
  (multiple-value-bind (d hash us row) (record stream)
    (unless (and (eql d depth) (eql hash key) (plusp us)) (error 'invalid-record))
    (values row us)))

(-> save-head (head model-path) null)
(defun save-head (head path)
  "Save a head in decimal form. The second field is the file format version."
  (with-open-file (out path :direction :output :if-exists :error)
    (let ((*print-readably* t) (*print-base* 10))
      (format out "~D 1 ~S" (head-depth head) (head-bias head))
      (loop for x across (head-weights head) do (format out " ~S" x))
      (terpri out))))

(-> load-head (model-path) head)
(defun load-head (path)
  "Read one versioned head."
  (with-open-file (in path)
    (multiple-value-bind (depth version bias weights) (record in)
      (unless (and (eql 1 version) (not (read-line in nil nil))) (error 'invalid-record))
      (make-head :depth depth :bias bias :weights weights))))
