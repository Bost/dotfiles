(define-module (scm-bin gx)
  #:use-module (scm-bin guix-cli))

(define-public (main args)
  (exit (apply run-guix (append '("guix") (cdr args)))))
