(asdf:defsystem "artificial-market"
  :description "A one-asset market with random and trend-following traders."
  :serial t
  :components ((:file "market")
               (:file "simulation")
               (:file "experiment"))
  :in-order-to ((test-op (test-op "artificial-market/tests"))))

(asdf:defsystem "artificial-market/tests"
  :depends-on ("artificial-market")
  :components ((:file "checks"))
  :perform (test-op (operation system)
             (uiop:symbol-call :artificial-market :run-checks)))
