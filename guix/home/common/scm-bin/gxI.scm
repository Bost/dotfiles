(define-module (scm-bin gxI)
  #:use-module (scm-bin guix-cli))

(define-public (main args)
  (list-guix-packages "--list-installed" (cdr args)))
