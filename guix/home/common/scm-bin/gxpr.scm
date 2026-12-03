(define-module (scm-bin gxpr)
  #:use-module (scm-bin guix-cli))

(define-public (main args)
  (exit
   (run-guix-with-profile
    (append (list "guix" "package"
                  (string-append "--load-path=" (guix-path "/common"))
                  (string-append "--load-path=" (guix-path "/home/common"))
                  (string-append "--profile=" (getenv "HOME") "/.guix-profile")
                  (string-append "--manifest="
                                 (guix-path "/profile-manifest.scm")))
            (cdr args)))))
