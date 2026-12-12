;;;; -- Source Check Tools --

;; Include flexi-streams explicitly for the conditional build of cl-unicode.
(asdf:defsystem #:lithoclast-check-tools
  :description "Development tools for checking Lithoclast source code."
  :depends-on  (#:cheque #:flexi-streams))
