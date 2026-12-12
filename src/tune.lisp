(in-package #:lithoclast)

(defparameter *readout-width* (* 3 *width*) "Number of features from layers 12, 22 and 34.")

(defparameter *branch* (* 2 *width*) "Offset of the residual after MLP 33.")

(defparameter *channels* (* 4 *width*) "Three residual streams and the ungated MLP output.")

(deftype fused-model ()
  "The bias paired with the readout weights and gate offsets."
  '(cons double-float channels))

(-> zeros () channels)
(defun zeros ()
  "Allocate a zero vector for one row or one set of parameters."
  (make-array *channels* :element-type 'double-float :initial-element 0d0))

(-> fused-row (stream integer) (values channels integer))
(defun fused-row (in key)
  "Decode the four vectors in the probe reply and verify the token checksum."
  (let* ((line  (or (read-line in nil nil) (error 'invalid-record)))
         (start (- (length line) (* 5 *channels*)))
         (sep (position #\Space line)) (row (zeros)))
    (unless (and sep (< 0 sep (1- start) 32) (char= (char line (1- start)) #\Space)
                 (loop for i below (1- start) always (or (= i sep) (digit-char-p (char line i))))
                 (= key (parse-integer line :end sep)))
      (error 'invalid-record))
    (dotimes (j *channels*)
      (let ((bits 0))
        (dotimes (k 5)
          (let ((digit (- (char-code (char line (+ start (* j 5) k))) 33)))
            (unless (<= 0 digit 84) (error 'invalid-record))
            (setf bits (+ (* 85 bits) digit))))
        (unless (and (< bits (ash 1 32)) (< (ldb (byte 8 23) bits) 255)) (error 'invalid-record))
        (setf (aref row j) (float (sb-kernel:make-single-float
                                   (if (logbitp 31 bits) (- bits (ash 1 32)) bits)) 1d0))))
    (values row (parse-integer line :start (1+ sep) :end (1- start)))))

(-> standardize (list) (values vector channels channels))
(defun standardize (rows)
  "Center and scale copies of ROWS. Use at least 1d-6 for the standard deviation."
  (let ((mean (zeros)) (scale (zeros)) (n (float (length rows) 1d0)))
    (dolist (x rows)
      (dotimes (j *channels*) (incf (aref mean j) (/ (aref x j) n))))
    (let ((centered (map 'vector (lambda (x) (map 'channels #'- x mean)) rows)))
      (loop for x across centered do
        (dotimes (j *channels*) (incf (aref scale j) (expt (aref x j) 2))))
      (dotimes (j *channels*) (setf (aref scale j) (max 1d-6 (sqrt (/ (aref scale j) n)))))
      (loop for x across centered do (map-into x #'/ x scale))
      (values centered mean scale))))

(-> logit (channels channels) double-float)
(defun logit (w x)
  "Add the learned step-zero MLP gate shift to the last residual before readout."
  (declare (type channels w x) (optimize (speed 3)))
  (let ((sum 0d0))
    (dotimes (j *branch*) (incf sum (* (aref w j) (aref x j))))
    (loop for j from *branch* below *readout-width* for k from *readout-width* do
      (incf sum (* (aref w j) (+ (aref x j) (* (aref w k) (aref x k))))))
    sum))

(-> backward (channels channels channels &key (:derivative double-float)) null)
(defun backward (w x gradient &key (derivative 1d0))
  "Accumulate the loss gradient for readout weights and FLUNG gate channels."
  (declare (type channels w x gradient) (double-float derivative) (optimize (speed 3)))
  (dotimes (j *branch*) (incf (aref gradient j) (* derivative (aref x j))))
  (loop for j from *branch* below *readout-width* for k from *readout-width* do
    (incf (aref gradient j) (* derivative (+ (aref x j) (* (aref w k) (aref x k)))))
    (incf (aref gradient k) (* derivative (aref w j) (aref x k)))))

(-> pair-gradient (channels channels channels &key (:gradient channels) (:contrast double-float)) null)
(defun pair-gradient (w a b &key gradient (contrast 1d0))
  "Differentiate softplus(A) + softplus(-B) + CONTRAST * softplus(A-B) for two logits."
  (flet ((sigmoid (x) (/ 1d0 (+ 1d0 (exp (max -600d0 (min 600d0 (- x))))))))
    (let* ((u (logit w a)) (v (logit w b)) (rank (* contrast (sigmoid (- u v)))))
      (backward w a gradient :derivative (+ (sigmoid u) rank))
      (backward w b gradient :derivative (- (+ (sigmoid (- v)) rank))))))

(-> adam (channels channels integer &key (:m channels) (:v channels) (:size integer) (:tune boolean)) null)
(defun adam (w gradient step &key m v size tune)
  "Take one Adam step. Update the gate offsets if TUNE is true."
  (declare (type channels w gradient m v) (optimize (speed 3)))
  (let ((c1 (- 1d0 (expt .9d0 step))) (c2 (- 1d0 (expt .999d0 step)))
        (divisor (float size 1d0)))
    (dotimes (j (if tune *channels* *readout-width*))
      (let* ((g    (/ (aref gradient j) divisor))
             (rate (if (< j *readout-width*) .0005d0 .01d0)))
        (setf (aref m j) (+ (* .9d0 (aref m j)) (* .1d0 g))
              (aref v j) (+ (* .999d0 (aref v j)) (* .001d0 g g)))
        (decf (aref w j) (/ (* rate (aref m j)) c1 (+ 1d-8 (sqrt (/ (aref v j) c2)))))))))

(-> raw-parameters (channels channels channels) fused-model)
(defun raw-parameters (w mean scale)
  "Convert normalized gate shifts to FLUNG units. Fold the training means into the bias."
  (let ((raw (map 'channels #'/ w scale)))
    (loop for j from *branch* below *readout-width* for k from *readout-width* do
      (setf (aref raw k) (* (aref raw k) (aref scale j))))
    (cons (- (logit raw mean)) raw)))

(-> train-fused (list &key (:contrast double-float) (:tune boolean) (:epochs (integer 1 *))) fused-model)
(defun train-fused (rows &key (contrast 1d0) (tune t) (epochs 12))
  "Fit a model to alternating benign and harmful ROWS for EPOCHS passes in batches of 32 pairs.
Use CONTRAST as the weight of the ranking loss. Update the gate offsets if TUNE is true."
  (unless (and (plusp (length rows)) (evenp (length rows))) (error 'invalid-record))
  (multiple-value-bind (xs mean scale) (standardize rows)
    (let* ((w (zeros)) (m (zeros)) (v (zeros)) (gradient (zeros)) (step 0)
           (rng (sb-ext:seed-random-state 1973)) (n (ash (length xs) -1))
           (order (coerce (loop for i below n collect (* 2 i)) 'vector)))
      (dotimes (epoch epochs)
        (loop for i downfrom (1- n) above 0 do
          (rotatef (aref order i) (aref order (random (1+ i) rng))))
        (loop for start from 0 below n by 32 for end = (min n (+ start 32)) do
          (fill gradient 0d0)
          (loop for p from start below end for i = (aref order p) do
            (pair-gradient w (aref xs i) (aref xs (1+ i)) :gradient gradient :contrast contrast))
          (adam w gradient (incf step) :m m :v v :size (- end start) :tune tune)))
      (raw-parameters w mean scale))))

(-> fused-score (fused-model channels &key (:offset double-float)) double-float)
(defun fused-score (model row &key (offset 0d0))
  "Add OFFSET to the logit for ROW and return the hyperbolic tangent of half the sum."
  (tanh (* .5d0 (+ (first model) (logit (cdr model) row) offset))))

(-> write-fused (fused-model model-path) null)
(defun write-fused (model path)
  "Write the bias, joint readout and additive MLP gate update to a new file."
  (with-open-file (out path :direction :output :if-exists :error)
    (format out "Lithoclast-12-22-34-v1~%~S~%" (car model))
    (loop for x across (cdr model) do (format out "~S~%" x))))

(-> read-fused (model-path) fused-model)
(defun read-fused (path)
  "Read a numeric model with exactly one gate update and three readout vectors."
  (with-open-file (in path)
    (unless (equal (read-line in nil nil) "Lithoclast-12-22-34-v1") (error 'invalid-record))
    (flet ((next ()
             (let ((line (read-line in nil nil)) (*read-eval* nil))
               (unless (and line (< 0 (length line) 64) (every (lambda (c) (find c "0123456789.+-dD")) line))
                 (error 'invalid-record))
               (with-input-from-string (s line)
                 (let ((x (number-field s)))
                   (unless (and (typep x 'double-float) (not (read-char s nil nil))) (error 'invalid-record))
                   x)))))
      (let ((bias (next)) (w (zeros)))
        (dotimes (j *channels*) (setf (aref w j) (next)))
        (when (read-char in nil nil) (error 'invalid-record))
        (cons bias w)))))
