(define-module (scm-bin gxhre)
  #:use-module (scm-bin guix-cli))

(define-public (main args)
  (let ((code (run-guix-with-profile
               (home-command "reconfigure" (cdr args)))))
    (unless (zero? code)
      (exit code))
    (format #t "# Remove Guix Home backup directories older than 7 days:~%")
    (exit (run-guix "find" (or (getenv "HOME") (error "HOME is unset"))
                    "-mindepth" "1" "-maxdepth" "1" "-type" "d"
                    "-name" "[0-9]*-guix-home-legacy-configs-backup"
                    "-mtime" "+7" "-exec" "rm" "--recursive" "--force"
                    "--" "{}" "+"))))
