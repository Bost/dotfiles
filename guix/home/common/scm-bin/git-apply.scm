(define-module (scm-bin git-apply)
;;; All used modules must be present in (@(services cli-utils) common-modules)
  #:use-module (bost common utils)
  #:use-module (srfi srfi-1)              ; any, append-map, filter
  #:use-module (ice-9 match)
  )

#|

#!/usr/bin/env -S guix repl --
!#

cd $dotf
# not '(apply main (command-line))'
echo -e "\n(main (command-line))" >> ./guix/home/common/scm-bin/git-apply.scm
./guix/home/common/scm-bin/git-apply.scm outbox/1-of-2-foo.patch outbox/2-of-2-bar.patch

|#

(define m (module-name-for-logging))
(evaluating-module)

(define usage
  "Usage: git-apply [--allow-risky] PATCH...
Apply each PATCH, in the given order, with `git am' in the current
repository and rename it to PATCH.applied. Stop at the first failure; the
failed patch keeps its name. Not to be confused with `git apply', which
changes only the working tree.

Refuse all the patches when one touches a file that tools run on their own,
see `risky-names', unless --allow-risky is given after reviewing them.
")

(define risky-names
  ;; Emacs evaluates .dir-locals*.el on visiting a file below it; direnv
  ;; loads .envrc on cd; .gitmodules sets submodule URLs and paths
  '(".dir-locals" ".envrc" ".gitmodules"))

(define (risky-paths patch)
  "Return the lines of `git apply --numstat' for PATCH whose path contains one
of `risky-names'. A rename shows its new name.
(risky-paths \"outbox/1-of-1-foo.patch\") ;=> (\"1\t0\t.envrc\")"
  (match (exec-argv-result (list "git" "apply" "--numstat" patch)
                           #:verbose #f)
    ((0 . lines)
     (filter (lambda (line)
               (any (lambda (name) (string-contains line name)) risky-names))
             lines))
    ((code . _)
     (format #t "git-apply: can't read the paths of ~a\n" patch)
     (exit (or code 1)))))

(define-public (main args)
  "Apply the patches in (cdr ARGS), see `usage'. Exit with git's exit code on
the first failure.
(main (list \"<ignored>\" \"outbox/1-of-1-foo.patch\"))"
  (let* [(allow-risky? (member "--allow-risky" (cdr args)))
         (patches (delete "--allow-risky" (cdr args)))]
    (when (or (null? patches)
              (member (car patches) '("-h" "--help")))
      (format #t usage)
      (exit (if (null? patches) 1 0)))
    (for-each
     (lambda (patch)
       (unless (file-exists? patch)
         (format #t "git-apply: no such patch: ~a\n" patch)
         (exit 1)))
     patches)
    (unless allow-risky?
      (let [(risky (append-map
                    (lambda (patch)
                      (map (lambda (line) (format #f "~a: ~a" patch line))
                           (risky-paths patch)))
                    patches))]
        (when (pair? risky)
          (format #t "git-apply: refused, risky paths:\n~a\n"
                  (string-join risky "\n"))
          (format #t "git-apply: review them, then rerun with --allow-risky\n")
          (exit 1))))
    (for-each
     (lambda (patch)
       (let [(code (wait-status->exit-code
                    (exec-system* #:verbose #t #:split-whitespace #f
                                  "git" "am" patch)))]
         (unless (zero? code)
           ;; git am prints how to go on: --continue, --skip, --abort
           (format #t "git-apply: stopped at ~a\n" patch)
           (exit code))
         (format #t "git-apply: applied, renamed to ~a.applied\n" patch)
         (rename-file patch (str patch ".applied"))))
     patches)))
(testsymb 'main)

(module-evaluated)
