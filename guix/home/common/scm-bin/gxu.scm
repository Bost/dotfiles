(define-module (scm-bin gxu)
  #:use-module (scm-bin guix-cli))

(define-public (main args)
  (run-with-search-term args "--upgrade="))
