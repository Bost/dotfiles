(define-module (scm-bin gxs)
  #:use-module (scm-bin guix-cli))

(define-public (main args)
  (exit (apply run-guix (append '("guix" "system") (cdr args)))))
