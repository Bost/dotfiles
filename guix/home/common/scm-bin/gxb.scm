(define-module (scm-bin gxb)
  #:use-module (scm-bin guix-cli))

(define-public (main args)
  (exit (apply run-guix (append '("guix" "build") (cdr args)))))
