(define-module (scm-bin gxse)
  #:use-module (scm-bin guix-cli))

(define-public (main args)
  (run-with-search-term args "--search="))
