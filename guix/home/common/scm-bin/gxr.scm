(define-module (scm-bin gxr)
  #:use-module (scm-bin guix-cli))

(define-public (main args)
  (exit (apply run-guix (append '("guix" "package" "--remove") (cdr args)))))
