;; Run with: sbcl --script implementation/reference-trace.lisp
(require :asdf)
(asdf:load-asd (merge-pathnames "artificial-market.asd" *load-truename*))
(asdf:load-system "artificial-market/tests" :verbose nil)
(artificial-market::reference-trace)
