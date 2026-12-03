(define-module (scm-bin gxA)
  #:use-module (scm-bin guix-cli))

(define-public (main args)
  (list-guix-packages "--list-available" (cdr args)))
