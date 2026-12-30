;; `guix pull` places a union of this file with %default-channels to
;; `~/.config/guix/current/manifest`. See
;; guile -c '(use-modules (guix channels)) (format #t "~a\n" %default-channels)'

;; This module is loaded via
;;     --load-path=/home/bost/dev/dotfiles/guix/systems/common
;; so the module-name is not (systems common home-channels)

(define-module (syst-channels)
  #:use-module (dotf config channels channel-defs)
  #:use-module (bost common utils)
  #:use-module (dotf memo)
  )

(define m (module-name-for-logging))
(evaluating-module)

(def* (syst-channels #:key
                     nonguix-commit
                     bstx-commit
                     guix-commit
                     (use-local-checkout #f)
                     #:allow-other-keys
                     )
  ((comp
    (lambda (lst)
      (if (or (host-edge?) (host-ecke?) (host-geek?))
          (append
           (list
            ;; pulls-in (bost common utils)
            (channel-bstx #:commit bstx-commit
                          #:use-local-checkout use-local-checkout)
            (channel-nonguix #:commit nonguix-commit
                             #:use-local-checkout use-local-checkout)
            ) lst)
          lst)))
   (list (channel-guix #:commit guix-commit))))

(module-evaluated)

(syst-channels
 ;; 2 December 2026 22:11
 ;; #:bstx-commit    "1d790710353d75dbc366e8ce79d6cd62e862985f"
 ;; #:nonguix-commit "c34986e6b23c50844cf7153596322a1e89714640"
 ;; #:guix-commit    "ee51a3fdc1cc768ec71172ecd488167a5f095181"

 ;; 7 December 2026 19:29
 ;; #:bstx-commit    "ddd3efb61337377f3f9150e87ec683dadf2b2d04"
 ;; #:nonguix-commit "7dfd201545cf44b9ded61d04a2b3f27b768a39c4"
 ;; #:guix-commit    "da72b1c1c9d2f3eae955bb0e4b3edfa400da66bb"

 ;; 9 December 2026 20:06
 ;; #:bstx-commit    "ddd3efb61337377f3f9150e87ec683dadf2b2d04"
 ;; #:nonguix-commit "7dfd201545cf44b9ded61d04a2b3f27b768a39c4"
 ;; #:guix-commit    "e1f873e50d75d6ca52076aae9d3d1bceb5edbc5b"

 ;; 11 December 2026 22:02
 ;; #:bstx-commit    "ddd3efb61337377f3f9150e87ec683dadf2b2d04"
 ;; #:nonguix-commit "7dfd201545cf44b9ded61d04a2b3f27b768a39c4"
 ;; #:guix-commit    "e68ce1b5d6058164c5d8129dd73456d969ce2475"

 ;; 13 December 2026 20:34
 ;; #:bstx-commit    "85e95d7e44561c5f507bd4d0938b2ccc7bb427b2"
 ;; #:nonguix-commit "7dfd201545cf44b9ded61d04a2b3f27b768a39c4"
 ;; #:guix-commit    "2ec0b0aceb25af6cf96c443da8febd8b40c78918"

 ;; 21 December 2026 01:04
 ;; #:bstx-commit    "ac26144e6ab9ce4691aca89dbc91ebd23b8b8c25"
 ;; #:nonguix-commit "f543be9cee2a123b0e55357a87118ea30831e9c4"
 ;; #:guix-commit    "6073a40eec387cda13bc90c2069ee55609d0de17"

 ;; Pending system reconfigure
 #:bstx-commit    "ac26144e6ab9ce4691aca89dbc91ebd23b8b8c25"
 #:nonguix-commit "e4b244df8a576ded0add7850a84c8a796f2c3e5d"
 #:guix-commit    "134ae756d87a68b2b3f2519024854cfdfdb2527a"

 #:use-local-checkout #f)

;; It makes no sense to add generation number to the comment. Generation numbers
;; are different on each computer
