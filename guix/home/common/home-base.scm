(define-module (home-base)
  #:use-module (dotf settings)
  #:use-module (bost common tests)
  #:use-module (bost common utils)
  #:use-module (dotf store-utils)
  #:use-module (dotf memo)

  ;; #:use-module (bost utils)
  #:use-module (dotf fs-utils)

  ;; home-packages-to-install
  #:use-module (config packages home-all)
  #:use-module (dotf config channels channel-defs)  ; channel-guix
  #:use-module (dotf config packages package-defs)  ; pkg-or-inferior
  #:use-module (gnu packages package-management)    ; flatpak

  #:use-module (services starship-dotfiles)
  #:use-module (services fish)
  #:use-module (services development-dirs)
  #:use-module (services cli-utils)
  #:use-module (services home-dir-config) ; home-config-service

  #:use-module (gnu home)
  #:use-module (gnu packages)
  #:use-module (gnu services)
  ;; program-file local-file
  #:use-module (guix gexp)
  #:use-module (gnu home services shells)
  #:use-module (gnu home services fontutils)
  ;; simple-service
  #:use-module (gnu home services)
  ;; pretty-print
  ;; #:use-module (ice-9 pretty-print)

  ;; the https://issues.guix.gnu.org/51359 has not been merged yet
  ;; home-git-service-type
  ;; #:use-module (gnu home services version-control)

  #:use-module (gnu packages commencement)
  #:use-module (srfi srfi-1) ; list-processing procedures
)

;; --- beg-keywords ------------------------------------------------------------
;; (read-set! keywords 'prefix) ; Allow both :keyword and #:keyword;
;; XXX Using Clojure-style keywords causes changes in derivation files!!!
;; $ guix build julia@1.8.5 --derivations -L $dtf/guix/common -L $dtf/guix/home/common
;; /gnu/store/dj66g7lhsq08v72db5pykj7km8hyw36l-julia-1.8.5.drv

(define kdir #:dir)
(define kurl #:url)
;; --- end-keywords ------------------------------------------------------------

;; TODO consider putting home and system configurations in one file
;; (if (getenv "RUNNING_GUIX_HOME") home system)

(define m (module-name-for-logging))
(evaluating-module)

(define (bash-config-file name content)
  (plain-file
   name
   (str
    "\n" "### echo \"home-bash-configuration -> " name ": begin $EMACSLOADPATH\""
    content
    "\n" "### echo \"home-bash-configuration -> " name ": end $EMACSLOADPATH\""
    )))
(testsymb 'bash-config-file)

(define (bashrc-additions)
  (str
;;; Also https://github.com/oh-my-fish/plugin-foreign-env
;;; 1. ~/.guix-home/setup-environment does:
;;;     source ~/.guix-home/profile/etc/profile"
;;; $ guix package --search-paths --profile=~/.guix-home/profile -I | wc -l
;;; 147
;;;
;;; $ guix package --search-paths --profile=~/.guix-profile -I | wc -l
;;; 160
;;; 2. `guix install` may require:
;;;      GUIX_PROFILE=$HOME/.guix-profile
;;;      source "$GUIX_PROFILE/etc/profile"
;;;    i.e. `. ~/.guix-profile/etc/profile`
   "\n"
   ))
(testsymb 'bashrc-additions)
(define bash-profile-content
  (str
   "\n" "export HISTFILE=$XDG_CACHE_HOME/.bash_history"
   ;; %H:%M:%S can be abbreviated by %T
   "\n" "export HISTTIMEFORMAT=\"[%Y-%m-%d %H:%M:%S] \""
   ;; "\n" "GUIX_PROFILE=$HOME/.guix-profile"
   ;; "\n" "source \"$GUIX_PROFILE/etc/profile\""
   "\n"
   ;; enable all profiles on login
   "\n" "export GUIX_EXTRA_PROFILES=$HOME/.guix-extra-profiles"
   "\n" "for i in $GUIX_EXTRA_PROFILES/*; do"
   "\n" "  profile=$i/$(basename \"$i\")"
   "\n" "  if [ -f \"$profile\"/etc/profile ]; then"
   "\n" "    GUIX_PROFILE=\"$profile\""
   ;; Noninteractive SSH shells can also read .bash_profile.
   "\n" "    if [[ $- == *i* ]]; then"
   "\n" "      printf 'Sourcing Guix profile: %s ...\\n' \"$profile\" >&2"
   "\n" "    fi"
   "\n" "    source \"$GUIX_PROFILE\"/etc/profile"
   "\n" "    { retval=\"$?\"; set +o xtrace; } 2>/dev/null"
   "\n" "  fi"
   "\n" "  unset profile"
   "\n" "done"
   ))

(def-public (non-env-var-services-base)
  ;; (format #t "~a Starting…\n" f)
  (append
   ;; (service home-xsettingsd-service-type)
   (starship-services)
   (list
    (service
     home-my-fish-service-type
     (home-my-fish-configuration))
    (service
     home-inputrc-service-type
     (home-inputrc-configuration
       (conditional-constructs
        `(("$include" .
           ,(local-file
             (user-dotf "/" ".inputrc")
             "inputrc"))))))

    (simple-service 'emoji-fontconfig
                    home-fontconfig-service-type
                    (list
                     '(alias
                       (family "emoji")
                       (prefer (family "Noto Color Emoji")))))

    (service
     home-bash-service-type
     (home-bash-configuration
;;; (guix-defaults? #t) ;; Add sane defaults to the top of the .bashrc

;;; Aliases will be defined after the contents of the bashrc field has been
;;; put in the .bashrc
;;; TODO fix the documentation:

;;; The aliases are on the top of the .bashrc
;;; (because of "(guix-defaults? #t)"???)


;;; When using 'bashrc - local-file' then the aliases are added to the .bashrc
;;; at the bottom. When using '(guix-defaults? #t)' then the aliases are on the
;;; top of the .bashrc.


;;; aliases for "l" "ll" "ls" come from the .bashrc template and will be
;;; overridden because see above
      ;; (aliases '())

      ;; List of file-like objects, which will be ADDED(!) to .bashrc.
      (bashrc
       (list
        (bash-config-file "bashrc" (bashrc-additions))
        (let* [(filename ".bashrc")]
          ;; this should work too:
          ;; (local-file ".bashrc" (fix-leading-dot ".bashrc"))
          (local-file
           (user-dotf "/" filename)
           (fix-leading-dot filename)))))

      ;; List of file-like objects, which will be ADDED(!) to .bash_profile
      (bash-profile
       (list
        (bash-config-file "bash-profile" bash-profile-content)
        ;; (local-file ".bashrc" "bash_profile") should work too
        ;; (local-file
        ;;  (user-dotf "/.bash_profile_additions")
        ;;  ;; prevent "guix home: error: invalid name: `.bash_profile'"
        ;;  "bash_profile_additions")
        )))))))

;; TODO check if GPG keys are present and show commands how to transfer them:
;; See `crep 'copy\ \/\ transfer'`

(define (pinnable-telegram-from-flatpak-service)
  "Like `telegram-from-flatpak-service', but with `flatpak' wrapped in
`pkg-or-inferior', so it can be pinned to a channel commit. Pinning it also pins
its propagated inputs, e.g. `gnupg', which would otherwise shadow a pinned
system version without appearing in `guix package --list-installed'."
  (service
   (@(bost home services package-management) home-flatpak-service-type)
   ((@(bost home services package-management) home-flatpak-configuration)
    (flatpak
     (pkg-or-inferior
      flatpak
      ;; #:channels (list (channel-guix #:commit "..."))
      ))
    (remotes
     '((flathub-remote
        . "https://flathub.org/repo/flathub.flatpakrepo")))
    (profile
     '((flathub-remote "org.telegram.desktop"))))))
(testsymb 'pinnable-telegram-from-flatpak-service)

(def-public (non-env-var-services-edge-ecke)
  "non-env-var-services-edge-ecke: docstring"
  (list
   (pinnable-telegram-from-flatpak-service)
   (development-dirs-service)
   (home-config-service)
   (cli-utils-service)
   ;; mcron-service

;;; fails with:
;;;   In procedure open-file: No such file or directory:
;;;   "eval \"$(direnv hook bash)\""
   ;; (simple-service
   ;;  'direnv-bash-hook
   ;;  home-bash-service-type
   ;;  (home-bash-extension
   ;;   (bashrc (list "eval \"$(direnv hook bash)\""))))


   ;; emacs-with-native-comp - ? native compilation ?
   ;; https://github.com/flatwhatson/guix-channel/blob/master/flat/packages/emacs.scm

   ;; https://github.com/search?q=home-fish-service-type&type=code
   ;; see https://github.com/babariviere/brycus/blob/e22cd0c0b75c5b4c95369fc95cce95ed299b63ff/guix/brycus/home-service.scm


;;; https://github.com/babariviere/dotfiles/blob/1deae9e15250c86cc235bb7b6e69ea770af7b13a/baba/home/gaia.scm
;;; https://github.com/babariviere/dotfiles/blob/guix/baba/home/gaia.scm
;;; [WIP] home: Add home-git-service-type https://issues.guix.gnu.org/54293 is
;;; not pulled yed
   ;; (service home-git-service-type
   ;;          (home-git-confqiguration
   ;;           (config
   ;;            `((user
   ;;               ((name . ,user-full-name)
   ;;                (email . ,user-mail-address)
   ;;                ;; (signingKey . "...")
   ;;                ))
   ;;              (github
   ;;               ((user . "Bost")))
   ;;              (remote
   ;;               ((pushDefault . "origin")))
   ;;              ;; (commit ((gpgSign . #t)))
   ;;              ;; (tag ((gpgSign . #t)))
   ;;              ))))
   ))

(define (gcc-filepath)
  ;; (user-home "/.guix-home/profile/bin/gcc")
  (format #f "~a/bin/gcc" (package-derivation-output!
                           (@(gnu packages commencement) gcc-toolchain))))
(testsymb 'gcc-filepath)

(define (claude-code-relative-path)
  "~/.local/bin/claude points at a binary file which hardcodes
/lib64/ld-linux-x86-64.so.2 as its ELF interpreter."
  ;; "/.local/bin" ; for Claude Code
  *unspecified*)

;; See also $dotf/.bashrc.martin
(def*-public (environment-vars
              #:optional (list-separator list-separator-bash)
              )
  "Variable inspection in Bash:
| env            | Exported environment variables              |
| printenv       | Exported environment variables              |
| set            | All shell variables and functions           |
| declare -p     | All shell variables with their declarations |
| declare -p foo | Declaration of a specific variable          |
| compgen -v     | Names of all shell variables                |
| declare -px    | Exported variables with their declarations  |
| declare -pF    | Defined function names                      |


`declare -p' is particularly useful because it preserves information about
variable attributes, such as whether a variable is exported (-x), readonly (-r),
indexed array (-a), or associative array (-A).

One subtle distinction: set also prints function definitions and can produce
multiline output, whereas declare -p focuses on variable declarations. For
interactive debugging, declare -p is usually the more convenient choice."
  ((comp
    ;; (lambda (v) (format #t "~a 0\n" m) v)
    )
   `(
     ;; Warn about deprecated Guile features
     ("GUILE_WARN_DEPRECATED" . "detailed")

     ;; CC and CMAKE_C_COMPILER may NOT need be defined in the environment, if
     ;; the "native-compiler-error (libgccjit.so: error invoking gcc driver)"
     ;; doesn't come up.
     ("CC"               . ,(gcc-filepath))
     ("CMAKE_C_COMPILER" . ,(gcc-filepath))

     ("dev"   . ,dev)
     ;; TODO unify value of `bin' with the value in the `PATH' definition
     ("bin"   . ,(user-home bin-dirpath))
     ("cheat" . ,(user-dev "/cheat"))
     ;; for --cores=$cores; see `jobs=$[$(nproc) * 95 / 100]'
     ;; --cores=n # Use n CPU cores; =0 use as many as available. (default=0)
     ("cores" . ,(number->string ((@(ice-9 threads) current-processor-count))))
     ("down"  . ,down)
     ("dotf"  . ,dotf)
     ("dtf"   . ,dtf)
     ("dtfg"  . ,dtfg)
     ("dgx"   . ,dgx)
     ("dbstx" . ,dbstx)
     ("dbst"  . ,dbst)
     ("dai"   . ,dai)
     ("dngx"  . ,dngx)
     ("dspd"  . ,dspd)
     ("dspg"  . ,dspg)
     ("dsps"  . ,dsps)
     ("dspc"  . ,dspc)
     ("dgl"   . ,(user-dev "/guile"))

     ("user_full_name"    . ,user-full-name)
     ("user_mail_address" . ,user-mail-address)

     ;; used by gps, gpl
     ("remotes" . ,(string-join (list "origin" "gitlab")
                                list-separator))

     ;; `guix edit ...' reads $VISUAL and/or $EDITOR environment variables
     ("EDITOR" . "g") ;; The 'guix' branch of Spacemacs

     ;; My own scripts and guix-home profile take precedence over $PATH.
     ("PATH" . , ((comp
                  (lambda (lst) (string-join lst list-separator))
                  (lambda (lst) (append lst (list "$PATH" "/usr/local/bin")))
                  (partial map user-home)
                  (partial remove unspecified-or-empty-or-false?))
                  (list
                   (str "/" scm-bin-dirname)
                   bin-dirpath
                   (claude-code-relative-path)

                   ;; gxpr installs Node and its bundled npm in this profile.
                   "/.guix-profile/bin"
                   "/.npm-packages/bin"

                   ;; rga: ripgrep, plus search in pdf, E-Books, Office
                   ;; docs, zip, tar.gz, etc.
                   ;; See https://github.com/phiresky/ripgrep-all
                   ;; "user-home-relative/path/to/ripgrep_all"
                   ))))))

(def*-public (environment-vars-edge-ecke
              #:optional (list-separator list-separator-bash)
              )
  ((comp
    ;; (lambda (v) (format #t "~a 0\n" m) v)
    )
   `(
     ;; Remedy against:
     ;; $ lein uberjar
     ;; Release versions may not depend upon snapshots.
     ;; Freeze snapshots to dated versions or set the LEIN_SNAPSHOTS_IN_RELEASE
     ;; environment variable to override.
     ("LEIN_SNAPSHOTS_IN_RELEASE" . "allowed")

     ;; JAVA_HOME definitions - see (changes require logout & login):
     ;;     /etc/profile.d/jdk.csh
     ;;     /etc/profile.d/jdk.sh
     ;;     /etc/environment
     ;; ("JAVA_HOME" . ,(string-append "/usr/lib/jvm/"
     ;;                             ;; "java-8-openjdk-amd64"
     ;;                                "java-11-openjdk-amd64"))

     ;; Setting the locale correctly:
     ;; https://systemcrafters.cc/craft-your-system-with-guix/installing-the-package-manager/#setting-the-locale-correctly
     ;; When 'setlocale: LC_ALL: cannot change locale'
     ;; ("GUIX_LOCPATH" . ,(user-home "/.guix-profile/lib/locale"))

     ;; needed by `help`; e.g. `help expand`
     ("BROWSER" . "firefox")

     ;; open man-pages in neovim
     ("MANPAGER" . "nvim +Man!")

     ;; for `flatpak run ...`
     ("XDG_DATA_DIRS" . ,((comp
                           (lambda (lst) (string-join lst list-separator)))
                          (list
                           (user-home "/.local/share/flatpak/exports/share")
                           "/var/lib/flatpak/exports/share"
                           (getenv "XDG_DATA_DIRS"))))

     ("dec"   . ,(user-home "/dec"))
     ("der"   . ,(user-home "/der")))))

(define-public (environment-variables-service srvc-name environment-vars)
  (simple-service
   srvc-name
   home-environment-variables-service-type
   environment-vars))
(testsymb 'environment-variables-service)

;;; TODO add:
;;;   'Practicalli Clojure CLI Config'
;;;   https://github.com/practicalli/clojure-cli-config/
;;; to the projects, then:
;;    mkcd $XDG_CONFIG_HOME/clojure/ && git fetch --tags origin
;;; Checkout the latest tag:
;;    git checkout $(git tag --sort=-creatordate | head -n 1)
;;
;;  # when the tags are named v1.0.1, v1.0.2 etc.
;;  # git checkout $(git tag --sort=-v:refname | head -n 1)

(define (projects-base)
  (list
   (list kdir "/dev/dotfiles" kurl "")))

(define (projects-edge-ecke)
  (append
   (list
    ;; (list kdir "/dev/elpa-mirror.d12frosted"    kurl "https://github.com/d12frosted/elpa-mirror")
    (list kdir "/dec/clj-time"                  kurl "")
    (list kdir "/dec/cljplot"                   kurl "")
    (list kdir "/dec/corona_cases"              kurl "")
    (list kdir "/dec/fdk"                       kurl "")
    (list kdir "/dec/monad_koans"               kurl "")
    (list kdir "/dec/morse"                     kurl "")
    (list kdir "/dec/utils"                     kurl "")
    (list kdir "/dec/cheatsheet"                kurl "")
    (list kdir "/dec/zark"                      kurl "")
    (list kdir "/dev/guix"                      kurl "https://codeberg.org/guix/guix.git")
    (list kdir "/dev/nonguix"                   kurl "https://gitlab.com/nonguix/nonguix")
    (list kdir "/dev/blog"                      kurl "")
    (list kdir "/dev/copy-sexp"                 kurl "")
    (list kdir "/dev/bstx"                      kurl "")
    (list kdir "/dev/jump-last"                 kurl "")
    (list kdir "/dev/kill-buffers"              kurl "")
    (list kdir "/dev/tweaks"                    kurl "ssh://git@codeberg.org/Bost/tweaks.git")
    (list kdir "/dev/notes"                     kurl "")
    (list kdir "/dev/farmhouse-light-mod-theme" kurl "")
    (list kdir "/dev/guile"                     kurl "https://codeberg.org/guile/guile.git")
    (list kdir "/dev/guile-git"                 kurl "https://gitlab.com/guile-git/guile-git.git")
    (list kdir "/dev/dotfiles"                  kurl "")
    )
   (projects-base)))

(define (projects-heroku)
  (append
   (list) ;; just for visual alignment
   (list
    (list kdir "/der/vesmir"                    kurl "")
    (list kdir "/der/vojto"                     kurl "")
    )))

;; wget https://raw.githubusercontent.com/technomancy/leiningen/stable/bin/lein
;; ln -s ~/dev/dotfiles/.lein
(def* (setup-project #:key dir url)
  "TODO See https://gitlab.com/guile-git/guile-git.git
Guile bindings to libgit2, to manipulate repositories of the Git."
  (let* [(user-dir (user-home dir))]
    (unless (access? user-dir F_OK)
      (if (not (unspecified-or-empty-or-false? url))
          (exec-system* #:verbose #t "git" "clone" "--quiet" url user-dir))
      (my-warn "~a dir : ~a; can't `git clone ...`. The url is empty.\n" f dir))))

(def-public (install-all-projects-base)
  "The `sgxr' pulls only from syst-channels, so make sure after the `sgxr' the
`gxp' is executed so that all channels become available again. Otherwise the
`gxhre' fails to execute."
  ;; (format #t "~a projects to install: ~a\n" f (length (projects)))
  (map (partial apply setup-project) (projects-base)))

(def-public (install-all-projects-edge-ecke)
  "The `sgxr' pulls only from syst-channels, so make sure after the `sgxr' the
`gxp' is executed so that all channels become available again. Otherwise the
`gxhre' fails to execute."
  ;; (format #t "~a projects to install: ~a\n" f (length (projects)))
  (map (partial apply setup-project) (projects-edge-ecke)))

(def-public (home-env-services-base)
  (append
   (non-env-var-services-base)
   (list (environment-variables-service 'env-vars-base
                                        (environment-vars)))))

(def-public (home-env-services-edge-ecke)
  (append
   (non-env-var-services-edge-ecke)
   (list (environment-variables-service 'env-vars-edge-ecke
                                        (environment-vars-edge-ecke)))
   (home-env-services-base)))

(module-evaluated)
