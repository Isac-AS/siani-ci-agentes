(in-package #:artificial-market)

(defun lag-one-correlation (sizes)
  "Pearson correlation of adjacent sizes, or NIL if undefined."
  (let ((n (1- (length sizes))))
    (when (>= n 2)
      ;; Center relative to the first pair so constant inputs give exact zeros.
      (let* ((x0 (aref sizes 0))
             (y0 (aref sizes 1))
             (mx (/ (loop for i below n sum (- (aref sizes i) x0)) n))
             (my (/ (loop for i from 1 to n sum (- (aref sizes i) y0)) n)))
        (loop for i below n
              for x = (- (aref sizes i) x0 mx)
              for y = (- (aref sizes (1+ i)) y0 my)
              sum (* x x) into xx
              sum (* y y) into yy
              sum (* x y) into xy
              finally (return (when (and (plusp xx) (plusp yy))
                                (/ xy (sqrt (float (* xx yy) 1d0))))))))))

(defun run-correlations (closes warmup)
  (let* ((n (- (length closes) warmup 1))
         (returns (make-array n))
         (changes (make-array n)))
    (loop for i below n for round from (1+ warmup)
          for previous = (aref closes (1- round))
          for close = (aref closes round)
          do (setf (aref returns i) (abs (log (/ (float close 1d0) previous)))
                   (aref changes i) (abs (- close previous))))
    (values (lag-one-correlation returns) (lag-one-correlation changes))))

(defun paired-summary (differences)
  (let* ((pairs (coerce differences 'vector))
         (n (length pairs)))
    (list :valid-pairs n
          :mean (when (plusp n) (/ (reduce #'+ pairs) n))
          :interval-95
          (when (>= n 2)
            (let ((rng (sb-ext:seed-random-state 9001))
                  (means (make-array 10000)))
              (dotimes (i (length means))
                (setf (aref means i)
                      (/ (loop repeat n sum (aref pairs (random n rng))) n)))
              (setf means (sort means #'<))
              ;; Nearest-rank 2.5th and 97.5th percentiles.
              (list (aref means 249) (aref means 9749)))))))

(defun summarize-pairs (pairs)
  "Summarize (control . mixed) correlations in seed order."
  (let ((differences (loop for (control . mixed) in pairs
                           when (and control mixed) collect (- mixed control))))
    (append (paired-summary differences)
            (list :excluded-pairs (- (length pairs) (length differences))
                  :undefined-control (count nil pairs :key #'car)
                  :undefined-mixed (count nil pairs :key #'cdr)))))

(defun run-experiment (seeds &key (rounds 5500) (warmup 500) (output *standard-output*))
  "Run control and mixed markets for each distinct nonnegative integer in SEEDS (a list).
Write per-run correlations as CSV to OUTPUT and return paired summaries.
An empty CSV field denotes an undefined correlation."
  (check-type rounds (integer 1 *))
  (unless (and (integerp warmup) (<= 0 warmup) (< warmup rounds))
    (error "WARMUP must be an integer from zero through ~D." (1- rounds)))
  (let ((seen (make-hash-table)))
    (dolist (seed seeds)
      (check-type seed (integer 0 *))
      (when (gethash seed seen)
        (error "Seed ~D occurs twice; each pair must use a distinct seed." seed))
      (setf (gethash seed seen) t)))
  (write-line "seed,followers,rounds,warmup,absolute_log_return_ac1,absolute_price_change_ac1"
              output)
  (let ((return-pairs '())
        (change-pairs '()))
    (dolist (seed seeds)
      (flet ((measure (followers)
               (let ((closes (run-simulation :seed seed :followers followers :rounds rounds)))
                 (multiple-value-bind (returns changes) (run-correlations closes warmup)
                   (format output "~D,~D,~D,~D,~@[~,8F~],~@[~,8F~]~%"
                           seed followers rounds warmup returns changes)
                   (values returns changes)))))
        (multiple-value-bind (control-returns control-changes) (measure 0)
          (multiple-value-bind (mixed-returns mixed-changes) (measure 30)
            (push (cons control-returns mixed-returns) return-pairs)
            (push (cons control-changes mixed-changes) change-pairs)))))
    (list :absolute-log-return (summarize-pairs (nreverse return-pairs))
          :absolute-price-change (summarize-pairs (nreverse change-pairs)))))
