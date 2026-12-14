;; This "home-environment" file can be passed to 'guix home reconfigure'
;; to reproduce the content of your profile.  This is "symbolic": it only
;; specifies package names.  To reproduce the exact same profile, you also
;; need to capture the channels being used, as returned by "guix describe".
;; See the "Replicating Guix" section in the manual.

#|
# To prevent incorrect values in the ~/.guix-home/setup-environment (e.g.
# XDG_DATA_DIRS), reset environment variables to their default values by
# sourcing the default bash profile and run `guix home ...` command from bash:

source /etc/profile && baseLP=$HOME/dev/dotfiles/guix
guix home --allow-downgrades \
     -L $baseLP/common -L $baseLP/home/common \
     reconfigure $baseLP/home/home-kalus.scm
# -L --load-path

# The tilda `~' is only expanded by shells when it's the first character of a
# command-line argument. Use $HOME instead

;; see 'include', which unlike 'load', also works within nested lexical contexts
;; can't use the `~'
(load "/home/bost/dev/dotfiles.dev/guix/home/home-kalus.scm")
|#

(define-module (home-kalus)
  #:use-module (bost common utils)
  #:use-module (dotf memo)
  #:use-module (dotf fs-utils)
  #:use-module (services development-dirs)
  #:use-module (services cli-utils)
  #:use-module ((home-base) #:prefix home-base:)
  #:use-module (dotf config packages kalus) ; kalus-home-packages
  #:use-module (gnu home)
  #:use-module (gnu packages)
  #:use-module (gnu services)
  #:use-module (guix gexp)
  #:use-module (gnu home services shells)
  #:use-module (gnu home services)
  #:use-module (srfi srfi-1) ; list-processing procedures

  ;; the https://issues.guix.gnu.org/51359 has not been merged yet
  ;; home-git-service-type
  ;; #:use-module (gnu home services version-control)
  )

(define m (module-name-for-logging))
(evaluating-module)

(home-base:install-all-projects-base)

;; See also $dotf/.bashrc.martin
(def home-env
  (home-environment
   ;; Unlike on the other machines, not via $dotf/guix/profile-manifest.scm:
   ;; on kalus the home environment carries them, e.g. fzf and zoxide for
   ;; config.fish.
   (packages (kalus-home-packages))
   (services (home-base:home-env-services-base))))

(module-evaluated)
home-env
