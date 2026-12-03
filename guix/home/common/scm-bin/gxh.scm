(define-module (scm-bin gxh)
  #:use-module (scm-bin guix-cli))

(define-public (main args)
  (exit (apply run-guix (append '("guix" "home") (cdr args)))))
