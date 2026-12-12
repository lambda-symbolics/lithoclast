(require :asdf)

(defun splice-once (source marker replacement)
  "Require one exact match in the pinned decoder or probe."
  (let ((pos (search marker source)))
    (assert (and pos (not (search marker source :start2 (1+ pos)))))
    (concatenate 'string (subseq source 0 pos) replacement (subseq source (+ pos (length marker))))))

(defun tapped-decoder (path)
  "Capture the last token at the norm kernel, after recombining packed partial sums."
  (let ((source (uiop:read-file-string path)))
    (flet ((patch (marker replacement) (setf source (splice-once source marker replacement))))
      (patch "Buffer<float> x{T*D};" "Buffer<float> x{T*D}, taps{4*D};")
      (patch "bool packed = false, const float *parts = nullptr) {"
             "bool packed = false, const float *parts = nullptr, float *tap = nullptr, int layer = 0) {")
      (patch "r[j] = v;
        sum += v;"
             "if (tap && blockIdx.x + 1 == gridDim.x) {
            if (layer == 12) tap[i % D] = v;
            if (layer == 22) tap[D + i % D] = v;
            if (layer == 34) {
                tap[2*D + i % D] = v;
                tap[3*D + i % D] = float(value);
            }
        }
        r[j] = v;
        sum += v;")
      (patch "gate ? partial_branch : nullptr);"
             "gate ? partial_branch : nullptr, taps.data, i+1);"))
    source))

(let* ((decoder (merge-pathnames "run.hip" (uiop:ensure-directory-pathname (uiop:getenvp "FLUNG_SRC"))))
       (probe   (uiop:read-file-string "native/probe.hip"))
       (source  (splice-once probe "} // namespace flung" (uiop:read-file-string "native/fusion.hip"))))
  (setf source (splice-once source "#include \"run.hip\"" (tapped-decoder decoder)))
  (write-string (splice-once source "measure(engine, cache, ids, depth);"
                             "fused_measure(engine, cache, ids, depth);")))
