;; Run with: sbcl --script implementation/reference-trace.lisp
(load (merge-pathnames "market.lisp" *load-truename*))
(in-package #:artificial-market)

(let ((market (make-market))
      (a (make-trader :name 'a))
      (b (make-trader :name 'b))
      (c (make-trader :name 'c)))
  (flet ((check-round (close volume bids asks)
           (flet ((quote-row (order)
                    (list (trader-name (order-trader order)) (order-limit order))))
             (assert (= close (closing-price market)))
             (assert (= volume (market-volume market)))
             (assert (equal bids (mapcar #'quote-row (market-bids market))))
             (assert (equal asks (mapcar #'quote-row (market-asks market))))
             (format t "Round ~D   close ~D   volume ~D   bids ~S   asks ~S~%"
                     (market-round market) close volume bids asks))))
    (start-round market)
    (submit-order market a :buy 99)
    (submit-order market b :sell 101)
    (check-round 100 0 '((a 99)) '((b 101)))
    (assert (null (market-last-price market)))
    (assert (= 901 (free-cash market a)))
    (assert (= 9 (free-units market b)))

    (start-round market)
    (submit-order market c :buy 101)
    (check-round 101 1 '((a 99)) nil)

    (start-round market)
    (submit-order market b :sell 101)
    (check-round 101 0 '((a 99)) '((b 101)))

    (start-round market)
    (assert (= 1000 (free-cash market a)))
    (submit-order market a :buy 102)
    (check-round 101 1 nil nil))

  (let ((traders (list a b c)))
    (assert (equal '(899 1202 899) (mapcar #'trader-cash traders)))
    (assert (equal '(11 8 11) (mapcar #'trader-units traders)))
    (dolist (trader traders)
      (format t "~A   cash ~D   units ~D~%"
              (trader-name trader) (trader-cash trader) (trader-units trader)))))
