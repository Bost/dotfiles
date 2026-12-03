(define-module (scm-bin gxi)
  #:use-module (scm-bin guix-cli))

(define-public (main args)
  (exit (apply run-guix (append '("guix" "package" "--install") (cdr args)))))
