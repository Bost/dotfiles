(define-module (scm-bin gxp)
  #:use-module (scm-bin guix-cli))

(define-public (main args)
  (exit
   (run-guix-with-profile
    (append (list "guix" "pull" "--allow-untrusted-channels=no"
                  "--unsafe-channel-evaluation" "--allow-downgrades"
                  (string-append "--load-path=" (guix-path "/common"))
                  (string-append "--channels="
                                 (guix-path "/home/common/home-channels.scm")))
            (cdr args)))))
