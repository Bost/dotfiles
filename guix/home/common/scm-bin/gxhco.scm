(define-module (scm-bin gxhco)
  #:use-module (scm-bin guix-cli))

(define-public (main args)
  (exit (run-guix-with-profile (home-command "container" (cdr args)))))
