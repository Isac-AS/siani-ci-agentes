(in-package #:artificial-market)

(defun shuffle (vector rng)
  "Shuffle VECTOR in place using the run's random state."
  (loop for i from (1- (length vector)) downto 1
        do (rotatef (aref vector i) (aref vector (random (1+ i) rng))))
  vector)

(defun buy-probability (profile trend)
  (ecase profile
    (:random 1/2)
    (:trend (cond ((plusp trend) 7/10)
                  ((minusp trend) 3/10)
                  (t 1/2)))))

(defun trend-signal (closes previous)
  "Five-round simple return known at the close of PREVIOUS."
  (if (< previous 5)
      0
      (1- (/ (aref closes previous) (aref closes (- previous 5))))))

(defun decide (market trader close trend active-p side-draw offset)
  "Return (side . limit) for a one-unit proposal, or NIL to wait."
  (when (and active-p (null (resting-order market trader)))
    (let ((limit (max 1 (+ close offset))))
      (if (< side-draw (buy-probability (trader-profile trader) trend))
          (when (>= (trader-cash trader) limit) (cons :buy limit))
          (when (plusp (trader-units trader)) (cons :sell limit))))))

(defun run-round (market traders closes rng)
  (start-round market)
  (let* ((previous (1- (market-round market)))
         (close (aref closes previous))
         (trend (trend-signal closes previous))
         (arrivals (make-array (length traders)))
         (proposals (make-array (length traders))))
    ;; Draw in identity order for everyone before processing any proposals.
    (loop for trader across traders for id from 0
          do (setf (aref arrivals id) id
                   (aref proposals id)
                   (decide market trader close trend
                           (zerop (random 4 rng)) (/ (random 10 rng) 10)
                           (1- (random 3 rng)))))
    (loop for id across (shuffle arrivals rng)
          for proposal = (aref proposals id)
          when proposal do (submit-order market (aref traders id)
                                         (car proposal) (cdr proposal)))
    (setf (aref closes (market-round market)) (closing-price market))))

(defun run-simulation (&key (seed 101) (followers 0) (rounds 5500))
  "Return three vectors: closes (including round zero), volumes (one per
completed round), and the 60 traders with their final holdings."
  (check-type followers (integer 0 60))
  (check-type rounds (integer 1 *))
  (check-type seed (integer 0 *))
  (let* ((rng (sb-ext:seed-random-state seed))
         (market (make-market))
         (traders (map 'vector (lambda (id) (make-trader :name id))
                       (loop for id below 60 collect id)))
         (allocation (shuffle (copy-seq traders) rng))
         (closes (make-array (1+ rounds)))
         (volumes (make-array rounds)))
    (dotimes (i followers)
      (setf (trader-profile (aref allocation i)) :trend))
    (setf (aref closes 0) (closing-price market))
    (dotimes (i rounds)
      (run-round market traders closes rng)
      (setf (aref volumes i) (market-volume market)))
    (values closes volumes traders)))
