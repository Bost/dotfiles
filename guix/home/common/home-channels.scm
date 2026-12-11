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
 ;; 17 November 2026 14:28
 ;; #:nonguix-commit       "57b156aa003e2b6eacf979cac377e4b585bf3a19"
 ;; #:bstx-commit          "d18c7b445ac9758da87cec10e32eff1cc8fbac31"
 ;; #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 ;; #:guix-commit          "634839060dcfdab5819442225a154958b1f3df22"

 ;; 19 November 2026 01:59
 ;; #:nonguix-commit       "57b156aa003e2b6eacf979cac377e4b585bf3a19"
 ;; #:bstx-commit          "16a4eb9833d5d21fe4a271f481c7bc1cd74da7a6"
 ;; #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 ;; #:guix-commit          "f012abae216218963a5b1e5275575b4b50847b23"

 ;; 20 November 2026 15:27
 ;; #:nonguix-commit       "57b156aa003e2b6eacf979cac377e4b585bf3a19"
 ;; #:bstx-commit          "16a4eb9833d5d21fe4a271f481c7bc1cd74da7a6"
 ;; #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 ;; #:guix-commit          "6ce797d03f395311b559697af381d590942cc52a"

 ;; 20 November 2026 16:37
 ;; #:nonguix-commit       "57b156aa003e2b6eacf979cac377e4b585bf3a19"
 ;; #:bstx-commit          "22721bcd98676dd77250c2319f67ca71d7df02ce"
 ;; #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 ;; #:guix-commit          "0a08fa79a9e908ad6f7b449229153beae68af918"

 ;; 23 November 2026 13:50
 ;; #:nonguix-commit       "ee118ce90d55c9d80af11295f28d6f971369161c"
 ;; #:bstx-commit          "2a14896c5679ef260c9a4d24eb188abbc4c4d1ee"
 ;; #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 ;; #:guix-commit          "8006c9845bb7944e60e69bba495f8bb4c0e84d28"

 ;; 24 November 2026 16:45
 ;; #:nonguix-commit       "ee118ce90d55c9d80af11295f28d6f971369161c"
 ;; #:bstx-commit          "d862e239e68bd5f5494ec61a7c54a0f059532a4d"
 ;; #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 ;; #:guix-commit          "8044df96a2eb2da8d8e242f0de39495065ee342c"

 ;; 25 November 2026 17:03
 ;; #:nonguix-commit       "ee118ce90d55c9d80af11295f28d6f971369161c"
 ;; #:bstx-commit          "7cb5387450722ab8a358347ff8d077f92f246baa"
 ;; #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 ;; #:guix-commit          "6245638c88627e6c2d1e7e8b6d6ff4f620e260d3"

 ;; 27 November 2026 23:51
 ;; #:nonguix-commit       "6b8897cd6f3223b158c070cdc9cc638279f8c337"
 ;; #:bstx-commit          "7cb5387450722ab8a358347ff8d077f92f246baa"
 ;; #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 ;; #:guix-commit          "b79e740c8be882966bd0f28f3ca0bed50a14d27f"

 ;; 29 November 2026 16:22
 ;; #:nonguix-commit       "6b8897cd6f3223b158c070cdc9cc638279f8c337"
 ;; #:bstx-commit          "36bc768b29ea8f7baefdb27d7aece84fe6dcd644"
 ;; #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 ;; #:guix-commit          "0061b8d1d802be0aa083749ad1cc009639c96957"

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
 #:nonguix-commit       "7dfd201545cf44b9ded61d04a2b3f27b768a39c4"
 #:bstx-commit          "ddd3efb61337377f3f9150e87ec683dadf2b2d04"
 #:guix-ai-cloud-commit "6e8d113cf0e711dc32481a43f4876a43105c3b17"
 #:guix-commit          "e68ce1b5d6058164c5d8129dd73456d969ce2475"

 #:use-local-checkout #f)

;; It makes no sense to add generation number to the comment. Generation numbers
;; are different on each computer
