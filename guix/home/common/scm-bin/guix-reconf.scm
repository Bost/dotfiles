(define-module (scm-bin guix-reconf)
  #:use-module (bost common utils)
  #:use-module ((dotf fs-utils) #:select (user-dtf))
  #:use-module ((bost common monad) #:select (guix-shell-command-failure))
  #:use-module (guix monads)
  #:use-module (ice-9 format)
  #:use-module (ice-9 getopt-long)
  #:use-module (ice-9 match)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 textual-ports)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-8)
  #:use-module (srfi srfi-13)
  )

(define (fail message . args)
  (apply die (str msgerr " guix-reconf: " message) args))

(define (run command . args)
  (guix-shell-command-failure
   command
   (apply exec-system* #:verbose #t #:split-whitespace #f command args)))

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

(define-public (main args)
  "Usage: guix-reconf [--channels=latest|pinned] [PACKAGE ...]
Reconfigure Guix Home and System.
  --channels=latest  Advance to the latest channels and record pins (default).
  --channels=pinned  Sync to the existing pins without editing channel files.
  --help             Show this help."
  (let* ((options (getopt-long args '((channels (value #t)) (help))))
         (channels (option-ref options 'channels "latest"))
         (edit-channels? (string=? channels "latest"))
         (packages (option-ref options '() '()))
         (home (user-dtf "/guix/home/common/home-channels.scm"))
         (system (user-dtf "/guix/systems/common/syst-channels.scm"))
         (home-block #f))
    (when (option-ref options 'help #f)
      (display (procedure-documentation main))
      (newline)
      (exit 0))
    (when (> (count (lambda (entry) (eq? (car entry) 'channels)) options) 1)
      (fail "Specify --channels only once"))
    (unless (member channels '("latest" "pinned"))
      (fail "Expected --channels=latest or --channels=pinned, got ~s"
            channels))
    (match
        (with-monad compose-commands-guix-shell
          (>>= (return '())
               (lambda (_)
                 (when edit-channels?
                   (update-channels home "home-channels" '())))
               (lambda (_) (run "gxp"))
               (lambda (_)
                 (apply run "gxpr"
                        (map (partial str "--install=") packages)))
               (lambda (_)
                 (when edit-channels?
                   (with-described-channels "guix-describe"
                     (lambda (block)
                       (update-channels home "home-channels" block)
                       (set! home-block block)))))
               (lambda (_) (run "gxhre"))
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
