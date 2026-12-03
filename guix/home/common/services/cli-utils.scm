(define-module (services cli-utils)
  #:use-module (bost common srfi-1-smart)
  #:use-module (bost common utils)
  #:use-module (bost common tests)
  #:use-module (dotf settings)
  #:use-module (dotf memo)
  #:use-module (dotf fs-utils)
  #:use-module (command-line)
  #:use-module (gnu home)
  #:use-module (gnu packages)
  #:use-module (gnu services)
  #:use-module (guix gexp)
  #:use-module (guix modules) ; source-module-closure guix-module-name?
  #:use-module ((bost gnu packages emacs-build) #:select (bost-common-modules))
  #:use-module (guix store) ; run-with-store
  #:use-module (guix monads) ; mlet
  #:use-module (guix derivations) ; build-derivations
  #:use-module (gnu home services shells)
  #:use-module (gnu home services)
  #:use-module (srfi srfi-1) ; list-processing procedures
  #:use-module (ice-9 pretty-print)
  #:use-module (ice-9 ftw)   ; file tree walk
  #:use-module (ice-9 regex)
  #:use-module (dotf build-utils)
  #:use-module ((guix self) #:select (make-config.scm))
  )

(define m (module-name-for-logging))
(evaluating-module)

(define notes-dir "org-roam")

(define (list-all-files path)
  "(list-all-files notes-dir)"
  (let [(files '())]
    (define (file-collector filename statinfo flag base level)
      (when (equal? 'regular flag) ; it's a regular file
        (set! files (cons filename files)))
      #t)         ; continue traversing
    (nftw path file-collector)
    files))
(testsymb 'list-all-files)

(def (expand-pattern relative-dir pattern)
  "Examples:
(expand-pattern relative-dir \".*\")  ;; crep
(expand-pattern relative-dir \"cli/git\")
(expand-pattern relative-dir \"cli/\")
(expand-pattern relative-dir \"cvs\")
"
  (let* [(absolute-dir (str home "/" relative-dir))]
    (remove
     (lambda (file) (ends-with? (dirname file) "compiled"))
     (if (string= ".*" pattern)
         (list-all-files absolute-dir)
         (let* [(re (let* [(b (basename pattern))]
                      (str (if (string-suffix? "/" b) "" ".*") b ".*")))
                (dir (str absolute-dir "/"
                          (let* [(d (dirname pattern))]
                            (if (string= "." d)   "" (str d "/")))
                          (let* [(dre (dirname re))]
                            (if (string= "." dre) "" (str dre "/")))))
                (rem-fn (if (string= pattern ".*")
                            (lambda _ #f)
                            file-is-directory?))]
           ((comp
             (partial remove rem-fn)
             (partial map (partial str dir))
             (partial remove (lambda (f) (member f (list "." ".."))))
             (lambda (p) (or p (list))) ;; the dir may not exist
             (partial scandir dir))
            (lambda (s) (string-match (basename re) s))))))))
(testsymb 'expand-pattern)

(define (full-filepaths patterns)
  "Returns a string containing paths. E.g.:
(full-filepaths (list \"ai\")) =>
(list \"/home/bost/org-roam/ai.scrbl\"
      \"/home/bost/org-roam/mainframe_and_host.scrbl\"
      \"/home/bost/org-roam/main.rkt\")
"
  ((comp
    ;; This is not needed. The string will be surrounded by single quotes.
    ;; (partial format #f "\"~a\"")
    ;; string-join
    flatten
    (partial map (partial expand-pattern notes-dir)))
   patterns))
(testsymb 'full-filepaths)

(define (with-fresh-config modules)
  "Replace the host's (guix config) in MODULES with a freshly-generated one,
avoiding the \"importing module (guix config) from the host\" warning."
  ;; The => spec form maps the module name to a file that provides it, and
  ;; make-config.scm emits a proper (define-module (guix config) …) computed at
  ;; your current Guix's parameters — same values as the host's, but
  ;; reproducibly, so the provenance warning goes away.
  (cons `((guix config) => ,(make-config.scm))
        (delete '(guix config) modules)))

(define (program-modules modules)
  "MODULES and their Guix, bstx, dotfiles and guix-cli dependencies,
with a fresh (guix config).
Without the closure e.g. (bost common tests) -> (guix build utils) isn't
imported and resolves only via the caller's GUILE_LOAD_PATH, which `sudo'
clears:
  sudo reboot
  ...
  no code for module (guix build utils)"
  (with-fresh-config
   (source-module-closure
    modules
    #:select? (lambda (module)
                (or (member module modules)
                    (equal? module '(scm-bin guix-cli))
                    (guix-module-name? module)
                    (memq (car module) '(bost dotf)))))))

(define (common-modules)
  `(
    (cli-common)
    (command-line)
    (dotf fs-utils)
    (dotf settings)
    ,@(bost-common-modules)
    (bost common tests) ; testsymb; `bost-common-modules' skips it
    (guix base16)
    (guix base32)
    (guix colors)
    (guix combinators)
    (guix config)
    (guix deprecation)
    (guix derivations)
    (guix diagnostics)
    (guix gexp)
    (guix i18n)
    (guix memoization)
    (guix monads)
    (guix profiling)
    (guix records)
    (guix remote-procedures)
    (guix serialization)
    (guix sets)
    (guix store)
    (guix utils)
    ))

(define (desc->store-name desc)
  "\"foo bar baz\" -> \"foo-bar-baz\"
A store item name may only contain [a-zA-Z0-9+-._?=]; replace anything else
by `-' so #:desc can be any human readable string."
  (let [(valid (char-set-union char-set:letter+digit (string->char-set "+-._?=")))]
    (string-map (lambda (c) (if (and (char-set-contains? valid c)
                                     (< (char->integer c) 128))
                                c
                                #\-))
                desc)))

(def* (service-file-general
       #:key utility desc scm-file module-name chmod-params files
       (excluded-files (list)) (other-files (list))
       #:rest args)
  "The priority is 1. module-name, 2. scm-file, 3. utility
TODO The `search-notes' program should read a `search-space-file' containing
a list of files to search through.
Example:
    chmod --recursive u=rwx,g=rwx,o=rwx /path/to/dir
"
  (trc "#:utility:" utility)
  (trc "#:desc:" desc)
  (trc "#:scm-file:" scm-file)
  (trc "#:module-name:" module-name)
  (trc "#:chmod-params:" chmod-params)
  (trc "#:files:" files)
  (trc "#:excluded-files:" excluded-files)
  (trc "#:other-files:" other-files)
  (trc "args:" args)
  (list
   (str scm-bin-dirname "/" utility)
   (program-file
    ;; program-file 1st param: name
    (cond
     [(equal? scm-file "chmod")        (str "chmod-plus-" chmod-params)]
     [(equal? scm-file "search-notes") (str "search-notes-" utility)]
     [#t                               (desc->store-name desc)])

    ;; program-file 2nd param: exp
    ;; TODO clarify if source-module-closure is needed only for imports of
    ;; guix modules?
    (let* [(symb-string (or scm-file utility))
           (symb (or module-name
                     (string->symbol symb-string)))
           (main-call ((comp (partial remove unspecified?))
                       (list
                        'main
                        (cond
                         [(equal? scm-file "chmod")
                          `(let [(cmd-line (command-line))]
                             (append (list (car cmd-line)
                                           ,chmod-params)
                                     (cdr cmd-line)))]
                         [(equal? scm-file "search-notes")
                          `(append
                            (command-line)
                            (list
                             ;; set-difference of lists containing strings
                             ,@(s-
                                (append other-files (full-filepaths files))
                                (full-filepaths excluded-files))))]
                         [#t `(command-line)]))))]
      (with-imported-modules
          (program-modules
           (append (common-modules)
                   `((scm-bin ,symb) (scm-bin describe-commits))))
        #~(begin
            (use-modules (scm-bin #$symb))
            #$main-call)))
    #:guile (@(gnu packages guile) guile-3.0-latest))))
(testsymb 'service-file-general)

(def* (service-file-utils
       #:key (verbose #t) utility fun exec-fun
       params
       profile       ; for Emacs launchers
       extra-modules
       #:allow-other-keys #:rest args)
  "Create pairs like
  (\"scm-bin/g\"         \"/gnu/store/...\") ; for emacs CLI utils
  (\"scm-bin/mount-axa\" \"/gnu/store/...\") ; for mount utils

Example:
(service-file-utils #:fun           'cli-general-command
                    #:exec-fun      'exec-background
                    #:extra-modules '()
                    #:utility       \"techo\"
                    #:params        \"echo \\\"foo\\\"\")

(service-file-utils #:fun           'cli-general-command
                    #:exec-fun      'exec-foreground
                    #:extra-modules '()
                    #:utility       \"techo\"
                    #:params        \"echo \\\"foo\\\"\")

(service-file-utils #:fun           'cli-general-command
                    #:exec-fun      'exec-system
                    #:extra-modules '()
                    #:utility       \"techo\"
                    #:params        \"echo \\\"foo\\\"\")

(service-file-utils #:exec-fun      'exec-foreground
                    #:extra-modules '((emacs-common))
                    #:utility       \"r\" #:fun 'create-launcher
                    ;; #:utility       \"er\" #:fun 'set-editable
                    ;; #:utility       \"kr\" #:fun 'pkill-server
                    #:params develop)

TODO The `search-notes' program should read a `search-space-file' containing
a list of files to search through."
  ;; (format #t "~a Starting…\n" f)

  (trc "#:verbose:" verbose)
  (trc "#:utility:" utility)
  (trc "#:fun:" fun)
  (trc "#:exec-fun:" exec-fun)
  (trc "#:params:" params)
  (trc "#:profile:" profile)
  (trc "#:extra-modules:" extra-modules)
  (trc "args:" args)

  (list
   (str scm-bin-dirname "/" utility)
   ((comp
     ;; (lambda (v) (format #t "~a 0 test-type : ~a\n" f (test-type v)) v)
     )
    (program-file
     utility
;;; (scheme-file name gexp (#:splice?) (#:guile) (#:set-load-path?))
;;; A procedure in module (guix gexp).
;;; Return an object representing the Scheme file NAME that contains GEXP.
;;; This is the declarative counterpart of 'gexp->file'.
     (let* [(symb-string scheme-file)
            (symb (or module-name
                      (string->symbol symb-string)))
            (new-args (remove-all-elements
                       args
                       (list
                        #:extra-modules ;; consumed by this procedure
                        )))
            (fixed-new-args (append-map
                             (lambda (k v)
                               (list k (if (symbol? v) `(quote ,v) v)))
                             (plist-keys new-args)
                             (plist-vals new-args)))
            (sexp
             `(begin
                (use-modules (ice-9 getopt-long)
                             (ice-9 regex)
                             ,@(common-modules)
                             ,@extra-modules)
                (handle-cli
                 ,@(if (member? #:verbose new-args) `() `(#:verbose ,verbose))
                 ,@fixed-new-args
                 (command-line))))]
       (trc "common-modules:" (common-modules))
       (trc "extra-modules:" extra-modules)
       (trc "sexp:" sexp)
       (with-imported-modules
           (program-modules (append (common-modules) extra-modules))
         #~#$sexp))
     #:guile (@(gnu packages guile) guile-3.0-latest)))))
(testsymb 'service-file-utils)

(define crc-other-files
  (flatten
   (append
    (map (partial expand-pattern "dec/corona_cases")
         (list
          "end"
          "clj"
          "src/corona/"
          "src/corona/api/"
          "src/corona/models/"
          "src/corona/msg/graph/"
          "src/corona/msg/text/"
          "src/corona/web/"
          "test/corona/"))
    (map (partial expand-pattern "dec/fdk")
         (list
          "end"
          "clj"
          "data/src/fdk/datasrc/"
          "data/src/fdk/"
          "data/test/fdk/"
          "env/dev/clj/fdk/cmap/"
          "env/dev/clj/"
          "env/prod/clj/"
          "env/prod/clj/fdk/cmap/"
          "src/clj/fdk/cmap/"
          "src/clj/fdk/cmap/web/controllers/"
          "src/clj/fdk/cmap/web/"
          "src/clj/fdk/cmap/web/middleware/"
          "src/clj/fdk/cmap/web/pages/"
          "src/clj/fdk/cmap/web/routes/"
          "src/clj/fdk/data/"
          "test/clj/fdk/cmap/"
          "src/cljs/fdk/cmap/")))))

(define cre-other-files
  ((comp
    ;; (lambda (v) (format #t "~a 3\n" m) v)
    (partial apply append)
    ;; (lambda (v) (format #t "~a 2\n" m) v)
    (partial map (partial apply expand-pattern))
    ;; (lambda (v) (format #t "~a 1\n" m) v)
    )
   (list
    ;; (get-src guix) points to a spacemacs-distros
    (list (substring (get-src guix)
                     (string-length (str home "/")))
          "core/el")
    (list "dev/kill-buffers" "el")
    (list "dev/dotfiles" ".sp.*macs")
    (list "dev/jump-last" "el")
    (list "dev/tweaks" "el")
    (list "dev/farmhouse-light-mod-theme" "el"))))

(def (search-notes-files)
  ;; (format #t "~a Starting…\n" f)
  (map
   (partial apply service-file-general)
   (list
    (list #:utility "crc"
          #:files (list "lisp/clojure")
          #:other-files crc-other-files
          #:scm-file "search-notes")

    (list #:utility "cre"
          #:files (list "editors/")
          #:other-files cre-other-files
          #:scm-file "search-notes")
    (list #:utility "crep"
          #:excluded-files (list "notes.scrbl")
          #:files (list ".*")
          #:scm-file "search-notes")
    (list #:utility "cra"
          #:files (list "ai")
          #:scm-file "search-notes")
    (list #:utility "crf"
          #:files (list "cli/find_and_grep")
          #:scm-file "search-notes")
;;; TODO crg should also search in the $dotf/guix/
    (list #:utility "crg" #:files (list "guix-guile-nix/")
          #:other-files (append (expand-pattern "dev/guix" "scm"))
          #:scm-file "search-notes")
    (list #:utility "crgi" #:files (list "cli/git")
          #:other-files (append (expand-pattern "dev/dotfiles" ".gitconfig"))
          #:scm-file "search-notes")
;;; TODO crl should search in the $dotf/.config/fish and other profile files
    (list #:utility "crl" #:files (list "guix-guile-nix/" "cli/"
                                        ;; simple files
                                        "network" "cvs" "gui")
          #:other-files (append (expand-pattern "dev/dotfiles" ".bash"))
          #:scm-file "search-notes")
    (list #:utility "crli" #:files (list "cli/listing")
          #:scm-file "search-notes")
    (list #:utility "crr" #:files (list "lisp/racket")
          #:other-files (append (expand-pattern "der/search-notes" "rkt"))
          #:scm-file "search-notes")
;;; TODO create-def--emacs-<type>-<profile> crct - search in category-theory notes
;;; TODO crs should be like crl
    (list #:utility "crs" #:files (list "cli/shells")
          ;; #:other-files (append (expand-pattern "dev/dotfiles" ".bash"))
          #:scm-file "search-notes")
    (list #:utility "cru" #:files (list "utf8")
          #:scm-file "search-notes"))))
(testsymb 'search-notes-files)

(define (eza-command . args)
  (apply
   (partial format #f "eza ~a ~a"
            (string-join
             (list
              "-abghHliS"
              ;; "a" ;; this second 'a' also displays '..':
;;; $ exa -aabghHliS --color=always --time-style=full-iso /home/bost/.lein
;;; inode Permissions Links  Size Blocks User Group Date Modified                       Name
;;; 11844576 lrwxrwxrwx      1    29      0 bost users 2022-04-11 13:26:27.833652179 +0200 . -> /home/bost/dev/dotfiles/.lein
;;; 28578649 drwxr-xr-x     18     -      - bost users 2023-11-03 01:28:21.806608724 +0100 ..
;;; 28603148 .rw-r--r--      1 1.7Ki      8 bost users 2023-10-02 11:23:42.290304922 +0200 profiles.clj

;;; "d" ;; this displays the arrow -> '..' for the links, ...
;;; $ exa -daabghHliS --color=always --time-style=full-iso /home/bost/.lein
;;; inode Permissions Links Size Blocks User Group Date Modified                       Name
;;; 11844576 lrwxrwxrwx      1   29      0 bost users 2022-04-11 13:26:27.833652179 +0200 /home/bost/.lein -> /home/bost/dev/dotfiles/.lein
;;; ... however it doesn't list the content of directories:
;;; $ exa -daabghHliS --color=always --time-style=full-iso /home/bost
;;; inode Permissions Links Size Blocks User Group Date Modified                       Name
;;; 11796482 drwx------    115    -      - bost users 2023-11-03 19:51:27.577156745 +0100 /home/bost
              "--color=always" "--time-style=+%d-%m-%Y\\ %H:%M:%S")
             ))
   args))

(define (git-cmdstr . args)
 "TODO implement git-cmdstr without colors"
  (apply (partial format #f
                  ;; "git ~a"
                  ;; "git -c color.interactive=always ~a"
                  "git -c color.ui=always ~a") args))

(define ripgrep-utils-definition
  ((comp
    (partial map (partial
                  append
                  (list
                   ;; ripgrep returns 1 when nothing is found. Do not error out!
                   #:ignore-errors #t
                   ;; no verbosity for processing in the CLI pipeline
                   #:verbose #f
                   )))

    (partial
     append
     ((comp
       ;; (lambda (v) (format #t "~a 1 ~a\n" f v) v)
       (partial fold append (list))
       ;; (lambda (v) (format #t "~a 0 ~a\n" f v) v)
       (partial
        map
        (lambda (context-lines)
          (list
           (list #:utility (str "rg" context-lines)
                 #:params (str "rg --ignore-case --pretty"
                               " --context=" context-lines))
           (list #:utility (str "rgt" context-lines)
                 #:params (str "rg --ignore-case --pretty --type=lisp"
                               " --context=" context-lines))))))
      (list "2" "4" "6" "8"))))
   (list
    (list #:utility "rgt"
          #:params "rg --ignore-case --pretty --type=lisp"
          #:desc "Rigprep LISP files"))))

(define rest-utils-definitions
  (list
   ;; (list #:utility "gxx"  #:params "guix" #:verbose #t )

   (list #:utility "guix-reconf" #:scm-file "guix-reconf"
         #:desc "Reconfigure Guix Home and System")

   ;; verbose with colors
   (list #:utility "f"   #:params "fd --color=always"
         #:verbose #t
         #:desc "Find entries in the filesystem")

   ;; no verbosity, no colors for processing in CLI pipeline by rigprep etc.
   (list #:utility "fc"  #:params "fd --color=never"
         #:verbose #f
         #:desc "Find entries in the filesystem. Suitable for CLI pipeline")

   ;; always lists to the end of file. I guess I need to use something else than `exec'
   (list #:utility "c"   #:params "bat --force-colorization"            #:desc "Better cat")
   (list #:utility "b"   #:params "bat --force-colorization"            #:desc "Better cat")
   (list #:utility "cl"  #:params "xsel --clipboard"                    #:desc "Show clipboard content")

   (list #:utility "l"   #:params (eza-command "")                      #:desc "List")
   (list #:utility "lh"  #:params (eza-command "--header")              #:desc "List with headers")
   (list #:utility "lT"  #:params (eza-command "--sort=time")           #:desc "List sorted by time, oldest on top")
   (list #:utility "lt"  #:params (eza-command "--sort=time --reverse") #:desc "List sorted by time, youngest on top")
;;; TODO lf: get the content of the current working directory, i.e emulate the
;;; globing expansion of "{*,.*}"
   (list #:utility "lf"  #:params ((comp
                                    eza-command
                                    (partial format #f "~a --list-dirs --oneline"))
                                   (getcwd))                            #:desc "List with full paths")


   ;; pwr and prw do the same (w and r are swapped)
   (list #:utility "pwr" #:params "chmod +rw")
   (list #:utility "prw" #:params "chmod +rw")
   (list #:utility "px"  #:params "chmod +x")

   (list #:utility "susp" #:params "xfce4-session-logout --suspend" #:desc "Suspend to RAM")
   ;; gifetare.fish:git fetch --tags … && git rebase …

   (list #:utility "girt"  #:params (git-cmdstr "remote"))
   (list #:utility "girtv" #:params (git-cmdstr "remote --verbose"))
   (list #:utility "gire"  #:params (git-cmdstr "rebase"))
   (list #:utility "girea" #:params (git-cmdstr "rebase --abort"))
   (list #:utility "girec" #:params (git-cmdstr "rebase --continue"))
   (list #:utility "girei" #:params (git-cmdstr "rebase --interactive"))
   (list #:utility "gires" #:params (git-cmdstr "rebase --skip"))
   (list #:utility "gife"  #:params (git-cmdstr "fetch"))
   (list #:utility "gico"  #:params (git-cmdstr "checkout"))
   (list #:utility "gico-" #:params (git-cmdstr "switch -"))
   (list #:utility "gicm"  #:params (git-cmdstr "checkout master"))
;;; TODO The push / pull / fetch utils (gips, gipsf, gipS, gipl, giplr, gife,
;;; ...) act on one remote only. The dotfiles and bstx are mirrored on github,
;;; gitlab and codeberg: these utils should use such a list of remotes, e.g.
;;; as `-all' variants (gips-all, gipl-all, ...). See also
;;; scm-bin/git-push-everywhere.scm, which pushes to all `git remote's.
;;; See also https://guix.gnu.org/blog/2026/extending-guix
   (list #:utility "gips"  #:params (git-cmdstr "push --verbose"))
   (list #:utility "gipsf" #:params (git-cmdstr "push --verbose --force-with-lease"))
   (list #:utility "giad"  #:params (git-cmdstr "add"))
   (list #:utility "giad." #:params (git-cmdstr "add ."))
   (list #:utility "giap"  #:params (git-cmdstr "add --patch"))
   (list #:utility "gibib" #:params (git-cmdstr "bisect bad"))
   (list #:utility "gibig" #:params (git-cmdstr "bisect good"))
   (list #:utility "gibir" #:params (git-cmdstr "bisect reset"))
   (list #:utility "gibr"  #:params (git-cmdstr "branch"))
   (list #:utility "gibrD" #:params (git-cmdstr "branch --force --delete"))
   (list #:utility "gibra" #:params (git-cmdstr "branch --all"))
   (list #:utility "gibrd" #:params (git-cmdstr "branch --delete"))
   (list #:utility "gibrm" #:params (git-cmdstr "branch --move"))
   (list #:utility "gici"  #:params (git-cmdstr "commit"))
   (list #:utility "gicia" #:params (git-cmdstr "commit --amend"))
   (list #:utility "gicmanoe" #:params (git-cmdstr "commit --amend --no-edit"))
   (list #:utility "gicob"  #:params (git-cmdstr "checkout -b"))
   (list #:utility "gicp"   #:params (git-cmdstr "cherry-pick"))
   (list #:utility "gidf"   #:params (git-cmdstr "diff --word-diff delete"))
   (list #:utility "gifeo"  #:params (git-cmdstr "fetch origin"))
   (list #:utility "gifeu"  #:params (git-cmdstr "fetch upstream"))
   (list #:utility "gila"   #:params (git-cmdstr "lg-all"))
   (list #:utility "gilh"   #:params (git-cmdstr "lg-head"))
   (list #:utility "gilo"   #:params (git-cmdstr "log"))
   (list #:utility "gimv"   #:params (git-cmdstr "mv"))
   (list #:utility "gipS"   #:params (git-cmdstr "push --force --verbose"))
   (list #:utility "gipl"   #:params (git-cmdstr "pull"))
   (list #:utility "giplr"  #:params (git-cmdstr "pull --rebase --verbose"))
   (list #:utility "girm"   #:params (git-cmdstr "rm"))
   (list #:utility "girsth" #:params (git-cmdstr "reset --hard"))
   (list #:utility "gishp"  #:params (git-cmdstr "stash pop"))
   (list #:utility "gishs"  #:params (git-cmdstr "stash save"))
   (list #:utility "gist"   #:params (git-cmdstr "status"))
   (list #:utility "gists"  #:params (git-cmdstr "status --short"))
   (list #:utility "gita"   #:params (git-cmdstr "tag --sort version:refname"))
   ;; #:desc "Show last 20 git logs: git lg-n 20 …'"
   (list #:utility "lg"     #:params (git-cmdstr "lg-n 20"))
   (list #:utility "lga"    #:params (git-cmdstr "lg"))

   ;;  -c <name>=<value>
   ;; Pass a configuration parameter to the command. The value given will
   ;; override values from configuration files. The <name> is expected in the
   ;; same format as listed by git config (subkeys separated by dots).
   (list #:utility "gs"     #:params (git-cmdstr "status"))

   ;; RIS (Reset to Initial State), a full terminal reset. Besides clearing the
   ;; screen, it resets:
   ;; - text attributes and colors, character sets (fixes the "line-drawing
   ;;   garbage" after cating a binary)
   ;; - scroll regions, tab stops, origin/wrap modes
   ;; - cursor visibility and shape, keypad and mouse modes
   ;; - bracketed-paste mode and other modes your shell enabled (Fish turns
   ;;   these back on at the next prompt, so that's harmless)
   ;; - the alternate screen, if a crashed full-screen program left you stuck in it
   (list #:utility "wp-hard"
         #:params "printf '\\ec'" #:desc "Full terminal reset")

   ;; Targeted terminal reset:
   ;; Move the cursor home, clear the visible screen, and clear the scrollback.
   ;; Nothing else about the terminal's state changes: colors, modes,and
   ;; settings the shell has enabled all stay as they were.
   (list #:utility "wp"
         #:params "printf '\\e[H\\e[2J\\e[3J'" #:desc "Targeted terminal reset")

   ;; reset everything and then explicitly clear scrollback in case the
   ;; emulator's RIS doesn't.
   (list #:utility "wp-soft"
         #:params "printf '\\ec\\e[3J'" #:desc "Less targeted terminal reset")
   ))
(testsymb 'rest-utils-definitions)

(def* (basic-cli-utils-files)
  (map (lambda (definition)
         (if (memq #:scm-file definition)
             (apply service-file-general definition)
             (apply service-file-utils
                    #:fun 'cli-general-command
                    #:exec-fun 'exec-foreground
                    #:extra-modules '()
                    definition)))
       (append ripgrep-utils-definition rest-utils-definitions)))
(testsymb 'basic-cli-utils-files)

(def (basic-cli-utils-background-files)
  ;; (call/cc (lambda (exit)))
  ((comp
    (partial map (comp
                  (partial apply service-file-utils)
                  (partial append (list
                                   #:fun 'cli-general-command
                                   #:exec-fun 'exec-background
                                   #:extra-modules '())))))
   (list
    ;; WTF? a newline appears on top of the terminal before the prompt.
    (list #:utility "loff"   #:params "xfce4-session-logout --logout --fast")
    )))
(testsymb 'basic-cli-utils-background-files)

(def (sudo-cli-utils-files)
  ;; (call/cc (lambda (exit)))
  ((comp
    (partial map (comp
                  (partial apply service-file-utils)
                  (partial append (list
                                   #:fun 'cli-general-command
                                   #:exec-fun 'exec-system
                                   #:extra-modules '())))))
   (list
    ;; Use different names to avoid overshadowing the utilities present in the
    ;; /run/current-system/profile/
    (list #:utility "shut"  #:params "sudo shutdown")
    (list #:utility "rboot" #:params "sudo reboot")
    )))
(testsymb 'sudo-cli-utils-files)

(define (mount-utils-files)
  ((comp
    (partial map (comp
                  (partial apply service-file-utils)
                  (lambda (disk-pair)
                    (let [(disk-operation (car disk-pair))
                          (disk-label     (cadr disk-pair))]
                      (list
                       #:fun disk-operation
                       #:exec-fun 'exec-foreground
                       #:params disk-label
                       #:utility (str disk-operation "-" disk-label)
                       #:extra-modules '((mount-common))))))))
   (cartesian
    (list 'mount 'unmount 'eject 'info)
    (mountable-devices))))
(testsymb 'mount-utils-files)

(define (emacs-cli-utils-service)
  ((comp
    (partial map (comp
                  (partial apply service-file-utils)
                  (partial append (list
                                   #:exec-fun 'exec-foreground
                                   #:extra-modules '((emacs-common)))))))
   (list
    (list #:utility  "d" #:fun 'create-launcher  #:profile develop)
    (list #:utility "ed" #:fun 'set-editable     #:profile develop)
    (list #:utility "kd" #:fun 'pkill-server     #:profile develop)

    (list #:utility  "cy" #:fun 'create-launcher #:profile cycle)
    (list #:utility "ecy" #:fun 'set-editable    #:profile cycle)
    (list #:utility "kcy" #:fun 'pkill-server    #:profile cycle)

    (list #:utility  "g" #:fun 'create-launcher  #:profile guix)
    (list #:utility "eg" #:fun 'set-editable     #:profile guix)
    (list #:utility "kg" #:fun 'pkill-server     #:profile guix)

    (list #:utility  "s" #:fun 'create-launcher  #:profile spgx)
    (list #:utility "es" #:fun 'set-editable     #:profile spgx)
    (list #:utility "ks" #:fun 'pkill-server     #:profile spgx)

    (list #:utility  "r" #:fun 'create-launcher  #:profile crafted)
    ;; TODO Move crafted-emacs user config from the project repo to the dotfiles
    ;; (list #:utility "er" #:fun 'set-editable  #:profile crafted)
    (list #:utility "kr" #:fun 'pkill-server     #:profile crafted)
    )))
(testsymb 'emacs-cli-utils-service)

(define (direct-utils-files)
  (map
   (partial apply service-file-general)
   (list
    (list #:utility "gx" #:desc "Run Guix")
    (list #:utility "gxA" #:desc "List available Guix packages")
    (list #:utility "gxb" #:desc "Build Guix packages")
    (list #:utility "gxh" #:desc "Run Guix Home")
    (list #:utility "gxhco" #:desc "Start a Guix Home container")
    (list #:utility "gxhre" #:desc "Reconfigure Guix Home")
    (list #:utility "gxhro" #:desc "Roll back Guix Home")
    (list #:utility "gxi" #:desc "Install Guix packages")
    (list #:utility "gxI" #:desc "List installed Guix packages")
    (list #:utility "gxp" #:desc "Pull Guix Home channels")
    (list #:utility "gxpr" #:desc "Apply Guix profile manifest")
    (list #:utility "gxr" #:desc "Remove Guix packages")
    (list #:utility "gxs" #:desc "Run Guix System")
    (list #:utility "gxse" #:desc "Search Guix packages")
    (list #:utility "gxu" #:desc "Upgrade Guix packages")

    (list #:utility "sgxsr"   #:desc "guix-pull-and-system-reconfigure")
    (list #:utility "extract" #:desc "extract-uncompress")

    (list #:utility "gg" #:desc "git-gui") ; Calls exec-background
    (list #:utility "gk" #:desc "git-repo-browser") ; Calls exec-background

    ;; A subprocess can't change its parent shell's working directory. The
    ;; actual `cd' is done by a `gicl' function in .bashrc / gicl.fish.
    (list #:utility "gicl" #:desc "git-clone-and-print-target-dir"
          #:scm-file "git-clone")

    ;; TODO guix-git-authenticate is broken
    ;; (list #:utility "guix-git-authenticate" #:desc "guix-git-authenticate")
    (list #:utility "guix-system-describe" #:desc "guix-system-describe")
    (list #:utility "guix-describe"        #:desc "guix-describe")
    (list #:utility "gpg-pinentry-setup"   #:desc "gpg-pinentry-setup")
    (list #:utility "qemu-vm"              #:desc "qemu-vm")
    (list #:utility "touch"                #:desc "touch with -p/--parents")
    (list #:utility "timestamp"            #:desc "timestamp")
    (list #:utility "git-apply"            #:desc "git-am-and-mark-applied")
    )))
(testsymb 'direct-utils-files)

(def-public (cli-utils-service)
  ;; (format #t "~a Starting…\n" f)
  ((comp
    ;; (lambda (v) (format #t "~a done\n" f) v)
    ;; 'simple-service name target value'. E.g.:
    ;; (simple-service 'my-mcron-job mcron-service-type #~(job '(next-hour (3)) "guix gc -F 2G"))
    (partial simple-service 'cli-utils-service home-files-service-type))
   (if (or (host-ecke?) (host-edge?))
       (append
        (search-notes-files)
        (basic-cli-utils-files)
        (basic-cli-utils-background-files)
        (sudo-cli-utils-files)
        (mount-utils-files)
        (emacs-cli-utils-service)
        (direct-utils-files)
        )
       (list))))
(testsymb 'cli-utils-service)

(module-evaluated)
