(define-module (syst-ecke)
  #:use-module ((syst-base) #:prefix syst-base:)
  #:use-module (kernel-utils)          ; append-to-default-kernel-arguments
  #:use-module (dotf settings)
  #:use-module (bost common utils)
  #:use-module (dotf memo)
  #:use-module (config packages syst-all)    ; syst-packages-to-install
  #:use-module (gnu)
  #:use-module (gnu system shadow)      ; user-group user-account-shell
  #:use-module (gnu system nss)         ; %mdns-host-lookup-nss
  #:use-module (guix)                   ; package-version
  #:use-module (gnu packages games)     ; steam-devices-udev-rules
  #:use-module (nongnu packages nvidia) ; replace-mesa nvda
  #:use-module (nongnu services nvidia) ; nvidia-service-type
)

;; no need to write: #:use-module (gnu services <module>)
(use-service-modules
 cups     ; printer
 desktop
 networking
 ssh
 linux    ; kernel-module-loader-service-type
 ;; lightdm  ; for lightdm-service-type
 ;; vnc      ; for xvnc-service-type
 sddm     ; for sddm-service-type
 ;; security-token ; usb card reader
 xorg     ; for gdm-service-type
 )

;; no need to write: #:use-module (gnu packages <module>)
(use-package-modules
 android  ; android-udev-rules - access smartphone via mtp://
 cups     ; lpinfo (printer)
 bash
 fonts    ; font-terminus font-tamzen
 gnome    ; gnome-desktop-service
 libusb   ; libmtp
 scanner  ; sane-backends
 shells   ; login shell

 ;; vim

 ;; Window Managers https://github.com/protesilaos/dotfiles#window-managers
 ;; sway          ; Wayland compositor compatible with i3
 ;; herbstluftwm  ; Tiling window manager for X11
 ;; bspwm         ; Tiling window manager based on binary space partitioning
 ;; i3-wm         ; Tiling window manager
 ;; xmonad        ; Tiling window manager

 ;; ...
 wm ;; provides "sway" "swaybg" "swayidle" "swaylock"

 ;; video
 ;; certs
 ;; version-control
 ;; terminals
 ;; disk
 ;; xdisorg
 ;; web-browsers
 )

(define m (module-name-for-logging))
(evaluating-module)

(define (sway-package-specifications)
;;; # Get the sway configuration file:
;;; mkdir -p $dotf/.config/sway
;;; # -O/--output-document works only if the given output file does not exist.
;;; wget https://raw.githubusercontent.com/swaywm/sway/master/config.in \
;;;      --output-document=$dotf/.config/sway/config

;;; Crafting a Minimal Sway Environment with Guix - System Crafters Live!
;;; https://www.youtube.com/live/OYbenLOm3Js?feature=share&t=5122
  (list
   "sway" "swaybg" "swayidle" "swaylock"
   "bemenu"   ;; Dynamic menu library and client program inspired by dmenu
   "ranger"   ;; Minimalistic console file manager with Vi key bindings
   #;"luakit" ;; Simple browser extensible by Lua based on WebKit & GTK+ toolkit
   #;"mpv"    ;; Audio and video player
   "termite"  ;; Minimal terminal emulator for use with tiling window managers
   ))

(define-public syst-config
  (operating-system
    (inherit (syst-base:syst-config-linux))

    ;; Resolve *.local host names via mDNS (avahi): the network printer found
    ;; by CUPS, dnssd://... -> NPIxxxxxx.local. Not in syst-base: kalus mustn't
    ;; reach it.
    (name-service-switch %mdns-host-lookup-nss)
    (keyboard-layout
     #;(operating-system-keyboard-layout (syst-base:syst-config))
     (syst-base:keyb-layout))
    (host-name host-ecke)
    (users (syst-base:users-config (list
                                    "video"  ;; video devices, e.g. webcams
                                    "kvm"    ;; qemu -enable-kvm as the user
                                    ;; "lp"     ;; control bluetooth devices
                                    )))
    (locale "fr_FR.utf8")

;;; Packages installed system-wide. Users can also install packages under their
;;; own account: use 'guix search KEYWORD' to search for packages and 'guix
;;; install PACKAGE' to install a package.
    (packages
     (append
      ;; (map specification->package (sway-package-specifications))
      (list)
      (syst-packages-to-install)
      %base-packages))

    ;; Tweaks for nvidia drivers to work
    (kernel-arguments
     (append-to-default-kernel-arguments
      (list
       "modprobe.blacklist=nouveau"
       "nvidia-drm.modeset=1"
       )))

    ;; (skeletons
    ;; `((".guile" ,(plain-file
    ;;               "guile"
    ;;               "(use-modules (ice-9 readline)) (activate-readline)"))))

    (services
     ;; TODO create macros pappend, premove, etc. - parallel processing
     (append
      (syst-base:services)
      (list

       ;; bolt-service-type doesn't exist in the upstream. However see
       ;;   https://noonker.github.io/posts/2025-01-17-hello-guix/
       ;;   https://lists.gnu.org/archive/html/help-guix/2021-08/msg00010.html
       ;; (service bolt-service-type) ; Thunderbolt

       (service cups-service-type
                (cups-configuration
                 (web-interface? #t)
                 (extensions
                  (list cups-filters hplip-minimal))))
;;; See https://git.sr.ht/~krevedkokun/dotfiles/tree/master/item/system/desktop.scm and/or
;;; https://github.com/nicolas-graves/dotfiles/blob/c91d5a0e29b631a1fa9720c18a827a71ffb66033/System.org
;;; `udev-rules-service' is more convenient than using ‘modify-services’ & co.
;;; see https://issues.guix.gnu.org/40454
       ;; (modify-services (syst-base:services)
       ;;                  (udev-service-type
       ;;                   config =>
       ;;                   (udev-configuration
       ;;                    (inherit config)
       ;;                    (rules (cons*
       ;;                            light
       ;;                            pipewire-0.3
       ;;                            android-udev-rules
       ;;                            libu2f-host
       ;;                            (udev-configuration-rules config))))))

       (udev-rules-service 'mtp libmtp) ;; mtp - Media Transfer Protocol
       (udev-rules-service 'android android-udev-rules
                           #:groups '("adbusers"))
       (udev-rules-service 'steam-devices steam-devices-udev-rules)

       ;; Set up local caching substitution server
       (service
        guix-publish-service-type
        (guix-publish-configuration
         ;; "0.0.0.0" means listen on all the network interfaces
         (host "0.0.0.0")
         ;; Advertise the service on the local network via the DNS-SD protocol,
         ;; using Avahi.
         ;; This allows neighboring Guix devices with discovery on (see
         ;; guix-configuration above) to discover this guix publish instance and
         ;; to automatically download substitutes from it.
         (advertise? #t)))

       ;; (service pcscd-service-type) ;; usb card reader


;;; GUI stuff ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

       ;; Prepare system environment for NVIDIA driver
       (service nvidia-service-type)

       ;; Configure GNOME desktop environment
       (service gnome-desktop-service-type
                ;; Enable NVIDIA support, only do this when the card is
                ;; used for displaying.
                ;; Adding the following leads to
                ;;   profile contains conflicting entries for packagekit
                ;; (gnome-desktop-configuration
                ;;  (gnome (replace-mesa gnome)))
                )

       ;; Configure Xorg display server. Only do this when the card is used for
       ;; displaying.
       (set-xorg-configuration
        (xorg-configuration
         (modules (cons nvda %default-xorg-modules))
         (drivers '("nvidia"))
         (keyboard-layout keyboard-layout)
         ;; -nolisten local: no abstract socket @/tmp/.X11-unix/X0, which any
         ;; process sharing the network namespace reaches, e.g. a guix shell
         ;; container started with --network. Clients use the socket file in
         ;; /tmp/.X11-unix.
         (server-arguments (append %default-xorg-server-arguments
                                   '("-nolisten" "local"))))

        ;; Simple Desktop Display Manager SDDM: for login screen
        ;; Recommended for KDE Plasma, LXQt desktop environments
        sddm-service-type)

       ;; (service mate-desktop-service-type)

       ;; ;; Configure TTYs and graphical greeter
       ;; (service
       ;;  console-font-service-type
       ;;  `(("tty1" . "LatGrkCyr-8x16")
       ;;    ("tty2" . ,(file-append
       ;;                font-tamzen
       ;;                "/share/kbd/consolefonts/TamzenForPowerline10x20.psf"))
       ;;    ("tty3" . ,(file-append
       ;;                font-terminus
       ;;                "/share/consolefonts/ter-132n")))

       ;;  ;; Larger font for HIDPI screens, however this is too large
       ;;  ;; (map (lambda (tty)
       ;;  ;;        (cons tty (file-append
       ;;  ;;                   font-terminus
       ;;  ;;                   "/share/consolefonts/ter-132n")))
       ;;  ;;      '("tty1" "tty2" "tty3"))
       ;;  )

       ;; (service greetd-service-type
       ;;          (greetd-configuration
       ;;           (greeter-supplementary-groups (list "video" "input"))
       ;;           (terminals
       ;;            (list
       ;;             ;; TTY1 is the graphical login screen for Sway
       ;;             (greetd-terminal-configuration
       ;;              (terminal-vt "1")
       ;;              (terminal-switch #t))

       ;;             ;; Set up remaining TTYs for terminal use
       ;;             (greetd-terminal-configuration (terminal-vt "2"))
       ;;             (greetd-terminal-configuration (terminal-vt "3"))))))

       ;; Configure swaylock as a setuid program
       ;; (service screen-locker-service-type
       ;;          (screen-locker-configuration
       ;;           (name "swaylock")
       ;;           (program (file-append swaylock "/bin/swaylock"))
       ;;           (using-pam? #t)
       ;;           (using-setuid? #f)))
       )

      ;; %desktop-services is the default list of services we are appending to.
      (modify-services %desktop-services
        (guix-service-type
         config =>
         (guix-configuration
          (inherit config)
          ;; Discover substitute servers on the local network using mDNS and
          ;; DNS-SD.
          (discover? #t)

          ;; Machines running `guix publish' service with (advertise? #t) don't
          ;; need to be in listed among substitute-urls ...
          (substitute-urls
           (append
            (list
             ;; Provides binary substitutes for the guix-science channel
             ;; "https://guix.bordeaux.inria.fr/" ; no route to host

             "https://substitutes.nonguix.org"
             )
            %default-substitute-urls))
          ;; ... however their signing keys must be among authorized-keys.
          (authorized-keys
           (append
            (list
             (local-file "./signing-key.edge.pub") ; needed!

             ;; siging-key from https://codeberg.org/guix-science/guix-science#readme
             (local-file "./signing-key.guix-science.pub")

             ;; wget https://substitutes.nonguix.org/signing-key.pub -O \
             ;;      signing-key.nonguix.pub
             (local-file "./signing-key.nonguix.pub")
             )
            %default-authorized-guix-keys))))

        ;; (sane-service-type _ => sane-backends)

        ;; (delete login-service-type)
        ;; (delete mingetty-service-type)
        ;; (delete console-font-service-type)
        ;; for sway - see the patch:
        ;;   Add a guide to the guix cookbook about setting up sway.
        ;;   https://issues.guix.gnu.org/issue/39271

        ;; service "xorg-server" must be defined only once (see above)

        ;; GNOME Desktop Manager GDM: graphical user login, display servers
        (delete gdm-service-type))))

;;; See
;;; https://guix.gnu.org/manual/en/html_node/Bootloader-Configuration.html
;;; https://www.gnu.org/software/grub/manual/grub/html_node/Invoking-grub_002dinstall.html#Invoking-grub_002dinstall
;;; https://github.com/babariviere/dotfiles/blob/guix/baba/bootloader/grub.scm
    (bootloader
     (bootloader-configuration
      (bootloader grub-efi-bootloader)
      (targets '("/boot/efi1")) ;; (target "/boot/efi")
      ;; keyboard-layout for the GRUB
      (keyboard-layout keyboard-layout)
      (menu-entries
       (list
        ;; sudo rg vmlinuz </path/to>/boot/grub/grub.cfg | head
        (let ((linux-version "7.0.0-48"))
          (menu-entry
           (label "Ubuntu 26.04.1 LTS")
           ;; vmlinuz - compressed linux kernel
           (linux (format #f "/boot/vmlinuz-~a-generic" linux-version))
           (linux-arguments
            ;; See /run/media/bost/fs-ubu-22.04.3/boot/grub/grub.cfg
            '("root=UUID=fe7ecf10-c42e-4bbf-b377-3a9346088e63"
              "ro"     ; mount the root filesystem as read only
              "quiet"  ; don't display console messages
              "splash" ; show a graphical "splash" screen while booting

              ;; Configure the kexec-based crash kernel. It reserves memory for
              ;; a secondary kernel used in case the main kernel crashes.
              "crashkernel=2G-4G:320M,4G-32G:512M,32G-64G:1024M,64G-128G:2048M,128G-:4096M"

              ;; In Ubuntu’s grub.cfg, $vt_handoff is a placeholder for GRUB to
              ;; dynamically manage terminal-to-graphical handoff. However, this
              ;; mechanism is unnecessary in Guix because the arguments are
              ;; passed directly to the kernel without relying on GRUB-specific
              ;; scripting features.
              ;;
              ;; If you explicitly include $vt_handoff in your Guix
              ;; linux-arguments, it will be passed as a literal string, which
              ;; the kernel won’t understand, potentially causing issues.
              #;"$vt_handoff"))
           (initrd
            (format #f "/boot/initrd.img-~a-generic" linux-version))))))))

;;; The list of file systems that get "mounted". The unique file system
;;; identifiers there ("UUIDs") can be obtained by running 'blkid' in a
;;; terminal.
    (file-systems
     (cons* (file-system
              (mount-point "/boot/efi1")
              (device (uuid "DC78-41C2" 'fat32))
              (type "vfat"))
            (file-system
              (mount-point "/")
              (device (uuid "67ce5d9c-7af1-4435-a2a9-68651ab9a281" 'ext4))
              (type "ext4"))
            ;; (file-system
            ;;   (mount-point "/boot/efi2")
            ;;   (device (uuid "B513-9669" 'fat32))
            ;;   (type "vfat"))
            %base-file-systems))

    ;; warning: List elements of the field 'swap-devices' should now use the
    ;; <swap-space> record, as the old method is deprecated.
    ;; See "(guix) operating-system Reference" for more details.
    ;;
    ;; Use the file '/swapfile' as swap space, which depends on the file system
    ;; mounted at '/'
    (swap-devices
     (list
      (swap-space
       (target "/swapfile")
       (dependencies (filter (file-system-mount-point-predicate "/")
                             file-systems)))))))

(module-evaluated)

syst-config ;; operating-system (or image) must be returned
