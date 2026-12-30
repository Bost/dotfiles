;; `guix pull` places a union of this file with %default-channels to
;; `~/.config/guix/current/manifest`. See
;; guile -c '(use-modules (guix channels)) (format #t "~a\n" %default-channels)'

;; This module is loaded via
;;     --load-path=/home/bost/dev/dotfiles/guix/home/common
;; so the module-name is not (home common home-channels)
(define-module (home-channels)
  #:use-module (gnu services)           ; simple-service
  #:use-module (gnu home services guix) ; home-channels-service-type

  #:use-module (dotf config channels channel-defs)
  #:use-module (bost common utils)
  #:use-module (dotf memo)
  )

(define m (module-name-for-logging))
(evaluating-module)

(define* (home-channels-edge-ecke #:key
                                  bstx-commit
                                  games-commit
                                  guix-ai-cloud-commit
                                  guix-android-commit
                                  guix-past-commit
                                  guix-science-commit
                                  guixrus-commit
                                  hask-clj-commit
                                  (use-local-checkout #f)
                                  )
  (list
   ;; dwl window manager for Wayland with dynamic configuration in Guile.
   ;; dwl-guile is a fork of the dwl Wayland Compositor (which is a
   ;; port of dwm - dynamic window manager for X).
   ;; (channel-home-service-dwl-guile)

   ;; When firefox substitutes are not available in the nonguix channel. Fetch
   ;; them from the guix-sciene
   ;; (channel-guix-science #:commit guix-science-commit)

   ;; (channel-guix-android #:commit guix-android-commit)

   ;; whereiseveryone
   ;; (channel-guixrus #:commit guixrus-commit #:use-local-checkout use-local-checkout)

   ;; (channel-hask-clj #:commit hask-clj-commit #:use-local-checkout use-local-checkout)

   ;; For factorio, pulls-in nonguix guix-past
   ;; (channel-games #:commit games-commit #:use-local-checkout use-local-checkout)

   ;; The `guix-past' channel is not needed directly, however it is required by
   ;; the `games' channel, which, without this pinning would pull from the
   ;; latest channel version
   ;; (channel-guix-past #:commit guix-past-commit)

   ;; (channel-home-service-dwl-guile)
   ;; (channel-flat)
   ;; (channel-rde)

   ;; pulls-in: guix nonguix guix-rust-past-crates
   (channel-bstx #:commit bstx-commit #:use-local-checkout use-local-checkout)

   ;; pulls-in: nonguix
   (channel-guix-ai-cloud #:commit guix-ai-cloud-commit #:use-local-checkout use-local-checkout)

   ))

(def* (home-channels #:key
                     bstx-commit
                     games-commit
                     guix-ai-cloud-commit
                     guix-android-commit
                     guix-commit
                     guix-past-commit
                     guix-science-commit
                     guixrus-commit
                     hask-clj-commit
                     nonguix-commit

                     (use-local-checkout #f)
                     #:allow-other-keys
                     )
  ((comp
    (lambda (lst)
      (if (or (host-edge?) (host-ecke?) (host-geek?))
          (append
           (list (channel-nonguix #:commit nonguix-commit
                                  #:use-local-checkout use-local-checkout))
           (home-channels-edge-ecke
            #:bstx-commit          bstx-commit
            #:guix-ai-cloud-commit guix-ai-cloud-commit
            #:games-commit         games-commit
            #:guix-android-commit  guix-android-commit
            #:guix-past-commit     guix-past-commit
            #:guix-science-commit  guix-science-commit
            #:guixrus-commit       guixrus-commit
            #:hask-clj-commit      hask-clj-commit

            #:use-local-checkout   use-local-checkout
            ) lst)
          lst)))
   (list (channel-guix #:commit guix-commit))))

(module-evaluated)

(home-channels
 ;; 2 December 2026 21:52
 ;; #:nonguix-commit       "c34986e6b23c50844cf7153596322a1e89714640"
 ;; #:bstx-commit          "1d790710353d75dbc366e8ce79d6cd62e862985f"
 ;; #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 ;; #:guix-commit          "ee51a3fdc1cc768ec71172ecd488167a5f095181"

 ;; 7 December 2026 16:48
 ;; #:nonguix-commit       "7dfd201545cf44b9ded61d04a2b3f27b768a39c4"
 ;; #:bstx-commit          "ddd3efb61337377f3f9150e87ec683dadf2b2d04"
 ;; #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 ;; #:guix-commit          "da72b1c1c9d2f3eae955bb0e4b3edfa400da66bb"

 ;; 9 December 2026 19:59
 ;; #:nonguix-commit       "7dfd201545cf44b9ded61d04a2b3f27b768a39c4"
 ;; #:bstx-commit          "ddd3efb61337377f3f9150e87ec683dadf2b2d04"
 ;; #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 ;; #:guix-commit          "e1f873e50d75d6ca52076aae9d3d1bceb5edbc5b"

 ;; 11 December 2026 21:48
 ;; #:nonguix-commit       "7dfd201545cf44b9ded61d04a2b3f27b768a39c4"
 ;; #:bstx-commit          "ddd3efb61337377f3f9150e87ec683dadf2b2d04"
 ;; #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 ;; #:guix-commit          "e68ce1b5d6058164c5d8129dd73456d969ce2475"

 ;; 13 December 2026 20:13
 ;; #:nonguix-commit       "7dfd201545cf44b9ded61d04a2b3f27b768a39c4"
 ;; #:bstx-commit          "85e95d7e44561c5f507bd4d0938b2ccc7bb427b2"
 ;; #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 ;; #:guix-commit          "2ec0b0aceb25af6cf96c443da8febd8b40c78918"

 ;; 21 December 2026 00:41
 ;; #:nonguix-commit       "f543be9cee2a123b0e55357a87118ea30831e9c4"
 ;; #:bstx-commit          "ac26144e6ab9ce4691aca89dbc91ebd23b8b8c25"
 ;; #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 ;; #:guix-commit          "6073a40eec387cda13bc90c2069ee55609d0de17"

 ;; 30 December 2026 13:44
 #:nonguix-commit       "e4b244df8a576ded0add7850a84c8a796f2c3e5d"
 #:bstx-commit          "ac26144e6ab9ce4691aca89dbc91ebd23b8b8c25"
 #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 #:guix-commit          "134ae756d87a68b2b3f2519024854cfdfdb2527a"

 #:use-local-checkout #f)

;; It makes no sense to add generation number to the comment. Generation numbers
;; are different on each computer
