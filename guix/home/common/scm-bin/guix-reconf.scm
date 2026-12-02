(define-module (scm-bin guix-reconf)
  #:use-module (bost common utils)
  #:use-module ((dotf fs-utils) #:select (user-dtf))
  #:use-module ((bost common monad) #:select (guix-shell-command-failure))
  #:use-module (guix monads)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-8)
  #:use-module (srfi srfi-13)
  #:use-module (srfi srfi-37)
  )

(define (fail message . args)
  (apply die (str msgerr " guix-reconf: " message) args))

(define (run command . args)
  (let ((argv (cons command args)))
    (guix-shell-command-failure
     command
     ;; exec-system* intercepts this argument as its own dry-run switch.
     (if (contains--gx-dry-run? args)
         (apply system* (dbg-exec argv))
         (apply exec-system* #:verbose #t #:split-whitespace #f argv)))))

(define pending-system " ;; Pending system reconfigure")

(define (pin-line? line)
  (string-match "^[ \t]+#:[a-z0-9-]+-commit[ \t]+\"[0-9a-f]{40}\"[ \t]*$"
                line))

(define (comment-pin line)
  (str " ;; " (string-trim line)))

(define (with-described-channels command consume)
  "Pass the date and pin lines from COMMAND to CONSUME after a successful run."
  (let* ((port (open-pipe* OPEN_READ command))
         (block (read-all-strings port))
         (failure (guix-shell-command-failure command (close-pipe port))))
    (or failure
        (match block
          ((date pin pins ...)
           (unless (and (string-prefix? " ;; " date)
                        (every pin-line? (cons pin pins)))
             (fail "Unexpected output from ~a" command))
           (consume block))
          (_ (fail "Unexpected output from ~a" command))))))

(define (system-block home-block)
  "Prepare system pins from the shared channels in HOME-BLOCK."
  (cons pending-system
        (map (lambda (name)
               (let* ((keyword (str "#:" name "-commit"))
                      (line (find (lambda (line)
                                    (string-prefix? (str " " keyword " ")
                                                    line))
                                  (cdr home-block))))
                 (unless line
                   (fail "guix-describe did not report a commit for ~a" name))
                 (str " " (string-pad-right keyword 16)
                      " " (last (string-tokenize line)))))
             '(bstx nonguix guix))))

(define (channel-edit path name block)
  "Return the original and updated text for the final channel call in PATH."
  (let* ((original (call-with-input-file path get-string-all))
         (lines (string-split original #\newline))
         (header (str "(" name)))
    (receive (before call)
        (break (lambda (line) (string=? line header)) lines)
      (unless (pair? call)
        (fail "Cannot find the final ~a call in ~a" name path))
      (receive (body end)
          (break (lambda (line)
                   (string-match (str "^[ \t]+#:use-local-checkout"
                                      "[ \t]+#(t|f)\\)[ \t]*$")
                                 line))
                 (cdr call))
        (let ((comment-or-blank? (lambda (line)
                                  (string-match "^[ \t]*(;.*)?$" line))))
          (unless (and (pair? end)
                       (every (lambda (line)
                                (or (pin-line? line) (comment-or-blank? line)))
                              body)
                       (every comment-or-blank? (cdr end)))
            (fail "Unexpected layout in the final ~a call in ~a" name path))
          (receive (history pending)
              (break (lambda (line) (string=? line pending-system)) body)
            (unless (or (null? pending)
                        (every (lambda (line)
                                 (or (pin-line? line) (string-null? line)))
                               (cdr pending)))
              (fail "Unexpected layout after pending system pins in ~a" path))
            (let* ((archived (map (lambda (line)
                                    (if (pin-line? line) (comment-pin line)
                                        line))
                                  history))
                   (recent (drop-while string-null? (reverse archived)))
                   (saved (and (pair? block)
                               (reverse (cons (car block)
                                              (map comment-pin (cdr block))))))
                   (history (reverse
                             (if (and saved
                                      (>= (length recent) (length saved))
                                      (equal? saved
                                              (take recent (length saved))))
                                 (drop-while string-null?
                                             (drop recent (length saved)))
                                 recent))))
              (values original
                      (string-join
                       (append before (list header) history
                               (if (null? block) '() (cons "" block))
                               (list "" " #:use-local-checkout #f)")
                               (cdr end))
                       "\n")))))))))

(define (update-channels path name block)
  "Update the final channel call while preserving other text and file mode."
  (let ((path (canonicalize-path path)))
    (receive (original updated) (channel-edit path name block)
      (unless (string=? original updated)
        (let* ((temp (str path ".XXXXXX"))
               (port (mkstemp! temp)))
          (dynamic-wind
            (lambda () #t)
            (lambda ()
              (display updated port)
              (close-port port)
              (chmod temp (stat:perms (stat path)))
              (unless (string=? original
                                (call-with-input-file path get-string-all))
                (fail "File changed while preparing the update: ~a" path))
              (rename-file temp path))
            (lambda ()
              (unless (port-closed? port) (close-port port))
              (when (file-exists? temp) (delete-file temp)))))))))

(define forwarding-options
  '(("args-gxp" . #\P)
    ("args-gxpr" . #\R)
    ("args-gxhre" . #\H)))

(define (parse-options args)
  "Collect options in reverse order, keeping each forwarded argument intact."
  (define (collect key)
    (lambda (option name value options)
      (acons key value options)))
  (define (prepare args)
    ;; SRFI-37 requires the attached form for long options with values.
    (match args
      (("--" . _) args)
      ((arg . rest)
       (let ((name (or (and (string=? arg "--channels") "channels")
                       (any (lambda (entry)
                              (and (or (string=? arg (str "--" (car entry)))
                                       (string=? arg (string #\- (cdr entry))))
                                   (car entry)))
                            forwarding-options))))
         (if name
             (match rest
               ((value . tail)
                (when (or (member value '("--" "--help" "--channels"))
                          (string-prefix? "--channels=" value)
                          (any (lambda (entry)
                                 (let ((long (str "--" (car entry))))
                                   (or (string=? value long)
                                       (string-prefix? (str long "=") value)
                                       (string=? value
                                                 (string #\- (cdr entry))))))
                               forwarding-options))
                  (fail "~a requires a value; use --~a=VALUE to forward ~s"
                        arg name value))
                (cons (str "--" name "=" value) (prepare tail)))
               (() (fail "~a requires a value" arg)))
             (cons arg (prepare rest)))))
      (() '())))
  (catch 'misc-error
    (lambda ()
      (args-fold (prepare (cdr args))
                 (cons* (option '("channels") #t #f (collect 'channels))
                        (option '("help") #f #f
                                (lambda (option name value options)
                                  (acons 'help #t options)))
                        (map (lambda (entry)
                               (option (list (car entry) (cdr entry)) #t #f
                                       (collect (string->symbol (car entry)))))
                             forwarding-options))
                 (lambda (option name value options)
                   (fail "Unrecognized option ~s" name))
                 (lambda (package options)
                   (acons 'args-gxpr (str "--install=" package) options))
                 '()))
    (lambda (key procedure message arguments . rest)
      (fail "~a" (apply format #f message arguments)))))

(define-public (main args)
  "Usage: guix-reconf [OPTION ...] [PACKAGE ...]
Reconfigure Guix Home and System.
  --channels=latest  Advance to the latest channels and record pins (default).
  --channels=pinned  Sync to the existing pins without editing channel files.
  --args-gxp,   -P ARG  Pass one argument unchanged to gxp.
  --args-gxpr,  -R ARG  Pass one argument unchanged to gxpr.
  --args-gxhre, -H ARG  Pass one argument unchanged to gxhre.
  --help             Show this help.
Repeat a forwarding option for each argument. Use --args-gxpr=ARG (or the
corresponding long option) for values that are themselves guix-reconf options.
A positional PACKAGE is shorthand for --args-gxpr=--install=PACKAGE."
  (let* ((options (parse-options args))
         (channels (assq-ref options 'channels))
         (edit-channels? (or (not channels) (string=? channels "latest")))
         (home (user-dtf "/guix/home/common/home-channels.scm"))
         (system (user-dtf "/guix/systems/common/syst-channels.scm"))
         (home-block #f))
    (define (forwarded key)
      (filter-map (lambda (entry) (and (eq? (car entry) key) (cdr entry)))
                  (reverse options)))
    (when (assq-ref options 'help)
      (display (procedure-documentation main))
      (newline)
      (exit 0))
    (when (> (count (lambda (entry) (eq? (car entry) 'channels)) options) 1)
      (fail "Specify --channels only once"))
    (unless (or edit-channels? (equal? channels "pinned"))
      (fail "Expected --channels=latest or --channels=pinned, got ~s"
            channels))
    (match
        (with-monad compose-commands-guix-shell
          (>>= (return '())
               (lambda (_)
                 (when edit-channels?
                   (update-channels home "home-channels" '())))
               (lambda (_) (apply run "gxp" (forwarded 'args-gxp)))
               (lambda (_) (apply run "gxpr" (forwarded 'args-gxpr)))
               (lambda (_)
                 (when edit-channels?
                   (with-described-channels "guix-describe"
                     (lambda (block)
                       (update-channels home "home-channels" block)
                       (set! home-block block)))))
               (lambda (_) (apply run "gxhre" (forwarded 'args-gxhre)))
               (lambda (_)
                 (when edit-channels?
                   (update-channels system "syst-channels"
                                    (system-block home-block))))
               (lambda (_) (run "sgxsr"))
               (lambda (_)
                 (when edit-channels?
                   (with-described-channels "guix-system-describe"
                     (lambda (block)
                       (update-channels system "syst-channels" block)))))))
      (('command-failed command code)
       (format (current-error-port) "~a guix-reconf: ~a failed (status ~a)~%"
               msgerr command code)
       (exit code))
      (_ (display "All fine\n")))))
