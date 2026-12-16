(defpackage #:artificial-market
  (:use #:cl)
  (:export #:run-simulation #:run-experiment))
(in-package #:artificial-market)

(defstruct trader name (cash 1000) (units 10) (profile :random))
(defstruct order trader limit expires-at)
(defstruct market bids asks (round 0) last-price (volume 0))

(defun closing-price (market)
  (or (market-last-price market) 100))

(defun start-round (market)
  (incf (market-round market))
  (flet ((expired-p (order)
           (<= (order-expires-at order) (market-round market))))
    (setf (market-bids market) (delete-if #'expired-p (market-bids market))
          (market-asks market) (delete-if #'expired-p (market-asks market))
          (market-volume market) 0)))

;; Holdings are totals. A resting bid reserves its limit and a resting ask
;; reserves one unit. Removing the order releases the reservation.
(defun free-cash (market trader)
  (let ((bid (find trader (market-bids market) :key #'order-trader)))
    (- (trader-cash trader) (if bid (order-limit bid) 0))))

(defun free-units (market trader)
  (- (trader-units trader)
     (if (find trader (market-asks market) :key #'order-trader) 1 0)))

(defun resting-order (market trader)
  (or (find trader (market-bids market) :key #'order-trader)
      (find trader (market-asks market) :key #'order-trader)))

(defun settle (market buyer seller price)
  (decf (trader-cash buyer) price)
  (incf (trader-cash seller) price)
  (decf (trader-units seller))
  (incf (trader-units buyer))
  (setf (market-last-price market) price)
  (incf (market-volume market)))

(defun submit-order (market trader side limit)
  "Submit one unit. Return the execution price, or NIL if the order rests."
  (check-type limit (integer 1 *))
  (let* ((buy-p (ecase side (:buy t) (:sell nil)))
         (best (first (if buy-p (market-asks market) (market-bids market)))))
    (when (resting-order market trader)
      (error "~A already has a resting order." (trader-name trader)))
    (unless (if buy-p (>= (trader-cash trader) limit) (plusp (trader-units trader)))
      (error "~A cannot cover the order." (trader-name trader)))
    (if (and best (if buy-p (>= limit (order-limit best)) (<= limit (order-limit best))))
        (let ((price (order-limit best))
              (other (order-trader best)))
          (if buy-p
              (progn (pop (market-asks market)) (settle market trader other price))
              (progn (pop (market-bids market)) (settle market other trader price)))
          price)
        (let ((new (list (make-order :trader trader :limit limit
                                     :expires-at (+ (market-round market) 3)))))
          ;; MERGE takes equal prices from its first list first: older orders win.
          (if buy-p
              (setf (market-bids market)
                    (merge 'list (market-bids market) new #'> :key #'order-limit))
              (setf (market-asks market)
                    (merge 'list (market-asks market) new #'< :key #'order-limit)))
          nil))))
