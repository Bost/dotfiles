(define-module (scm-bin gxhro)
  #:use-module (scm-bin guix-cli))

(define-public (main args)
  (exit (run-guix-with-profile
         (append '("guix" "home" "roll-back") (cdr args)))))
