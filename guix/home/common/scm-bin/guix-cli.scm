(define-module (scm-bin guix-cli)
  #:use-module (bost common exec)
  #:use-module (dotf fs-utils)
  #:use-module (ice-9 format)
  #:use-module (ice-9 ftw)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1))

(define-public (run-guix . argv)
  "Trace ARGV on stderr, execute it as given, and return its exit code."
  (format (current-error-port) "+ ~{~s~^ ~}~%" argv)
  (wait-status->exit-code (apply system* argv)))

(define-public (run-guix-with-profile argv)
  "Source the system profile before running ARGV, as with the Bash wrappers."
  (apply run-guix "bash" "-c"
         "set -e; source /etc/profile 2>/dev/null; exec \"$@\"" "bash" argv))

(define-public (guix-path . parts)
  "Return a path under the dotfiles Guix directory, honoring the dtf override."
  (apply string-append (or (getenv "dtf") (user-dtf)) "/guix" parts))

(define-public (home-command action args)
  "Build a Guix Home command for ACTION on this host."
  (append (list "guix" "home" "--allow-downgrades"
                (string-append "--load-path=" (guix-path "/common"))
                (string-append "--load-path=" (guix-path "/home/common"))
                action
                (guix-path "/home/home-" (gethostname) ".scm"))
          args))

(define-public (run-with-search-term args option)
  "Run Guix package with the operands in ARGS joined into one regexp."
  (when (null? (cdr args))
    (format (current-error-port) "Usage: ~a SEARCH-TERM...~%" (car args))
    (exit 2))
  (exit (run-guix "guix" "package"
                  (string-append option (string-join (cdr args))))))

(define (extra-profiles)
  "Return extra Guix profile roots that contain an etc/profile file."
  (let ((dir (getenv "GUIX_EXTRA_PROFILES")))
    (if (and dir (file-is-directory? dir))
        (filter-map (lambda (name)
                      (let ((profile (string-append dir "/" name "/" name)))
                        (and (file-exists?
                              (string-append profile "/etc/profile"))
                             profile)))
                    (scandir dir
                             (lambda (name) (not (string-prefix? "." name)))))
        '())))

(define-public (capture-guix-output argv)
  "Return stdout lines from ARGV or exit with the command's status."
  (let* ((port (apply open-pipe* OPEN_READ argv))
         (lines (read-all-strings port))
         (code (wait-status->exit-code (close-pipe port))))
    (unless (zero? code)
      (exit code))
    lines))

(define-public (list-guix-packages option args)
  "List packages across the registered, home, system and extra profiles."
  (let ((options (if (null? args)
                     (list (string-append option "="))
                     (cons (string-append option "=" (car args)) (cdr args))))
        (profiles (append (capture-guix-output
                           '("guix" "package" "--list-profiles"))
                          (list (string-append (getenv "HOME")
                                               "/.guix-home/profile")
                                "/run/current-system/profile")
                          (extra-profiles))))
    (for-each
     (lambda (profile)
       (let ((argv (append (list "guix" "package"
                                 (string-append "--profile=" profile))
                           options)))
         (format #t "+ ~a~%" (string-join argv))
         (for-each
          (lambda (line)
            (match (string-split line #\tab)
              ((name version _ location)
               (format #t "    ~25a ~22a ~a~%"
                       (string-trim-right name)
                       (string-trim-right version)
                       location))
              (_ (display line) (newline))))
          (capture-guix-output argv))))
     profiles)))
