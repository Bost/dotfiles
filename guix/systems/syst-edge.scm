;; ## Initially:
;; ## 1. From another host:
;; # By default git is not installed in the raw Guix iso image / installation.
;; # Clone the repo to /tmp so that no uncommitted files (with secrets) are transferred
;; git clone $dotf /tmp/dotf && scp -r /tmp/dotf edge:/tmp
;;
;; ## 2. From the edge machine:
;; dotf=/tmp/dotf
;; mkdir -p ~/.config/guix
;;
;; ## Run this file by (the `~' doesn't work as a value of --load-path):
;; # --fallback         fall back to building when the substituter fails
;; # -L --load-path
;; sudo guix system --fallback -L $dotf/guix/common -L $dotf/guix/systems/common reconfigure $dotf/guix/systems/syst-$(hostname).scm

(define-module (syst-edge)
  #:use-module ((syst-base) #:prefix syst-base:)
  #:use-module (boltd)
  #:use-module (kernel-utils)          ; append-to-default-kernel-arguments
  #:use-module (dotf settings)
  #:use-module (dotf fs-utils)         ; user-dotf
  #:use-module (bost common utils)
  #:use-module (dotf memo)
  #:use-module (config packages syst-all)   ; syst-packages-to-install
  #:use-module (gnu)
  #:use-module (gnu system shadow)     ; user-group; user-account-shell
  #:use-module (gnu system nss)        ; %mdns-host-lookup-nss
  #:use-module (guix)                  ; package-version
  #:use-module (guix gexp)
  ;; #:use-module (gnu packages games)    ; steam-devices-udev-rules
  #:use-module (nongnu packages nvidia) ; replace-mesa nvda
  #:use-module (nongnu services nvidia) ; nvidia-service-type
)

;; no need to write: #:use-module (gnu services <module>)
(use-service-modules
 cups     ; printer
 desktop
 networking
 ssh

 ;; Run `lightdm', the LightDM graphical login manager.
 lightdm  ; for lightdm-service-type

 ;; for xvnc-service-type - Run the Xvnc server, which creates a virtual X11
 ;; session and allow remote clients connecting to it via the remote framebuffer
 ;; (RFB) protocol.
 vnc

 ;; Run SDDM, a display and log-in manager for X11 and Wayland.
 sddm     ; for sddm-service-type

 ;; Run `pcscd', the PC/SC smart card daemon. (USB card reader)
 ;; security-token ; for pcscd-service-type

 ;; Run the GNOME Desktop Manager (GDM), which allows you to log in in a
 ;; graphical session, whether or not you use GNOME.
 xorg     ; for gdm-service-type
 )

;; no need to write: #:use-module (gnu packages <module>)
(use-package-modules
 android  ; android-udev-rules - access smartphone via mtp://
 base     ; grep
 bash
 cups     ; lpinfo (printer)
 gnome    ; gnome-desktop-service
 libusb   ; libmtp
 shells   ; login shell
 linux    ; brightnessctl
 )

(define m (module-name-for-logging))
(evaluating-module)

(define thunderbolt-pci-rescan-script
  (program-file
   "thunderbolt-pci-rescan"
   #~(begin
       ;; Avoid rescanning while NVIDIA is already loaded/owning or recovering
       ;; a GPU. This prevents wedging after surprise eGPU disconnects.
       (when (zero?
              (system* #$(file-append grep "/bin/grep")
                       "--quiet" "^nvidia "
                       "/proc/modules"))
         (exit 0))

       (call-with-output-file "/sys/bus/pci/rescan"
         (lambda (port)
           (display "1\n" port))))))

(define thunderbolt-rescan-udev-rule
  (udev-rule
   "99-thunderbolt-pci-rescan.rules"
   (string-join
    (list
     "ACTION==\"change\""
     "SUBSYSTEM==\"thunderbolt\""
     "ATTR{authorized}==\"1\""
     ;; Only trigger for the AORUS eGPU.  Broadly rescanning PCI for every
     ;; authorized Thunderbolt device is unnecessary and can be risky after
     ;; surprise-disconnects while the NVIDIA driver is wedged.
     "ATTR{device_name}==\"AORUS GAMING BOX\""
     (format #f "RUN+=\"~a\"\n" thunderbolt-pci-rescan-script))
    ", ")))

(define-public syst-config
  (operating-system
    (inherit (syst-base:syst-config-linux))

    ;; Resolve *.local host names via mDNS (avahi): the network printer found
    ;; by CUPS, dnssd://... -> NPIxxxxxx.local. Not in syst-base: kalus mustn't
    ;; reach it.
    (name-service-switch %mdns-host-lookup-nss)

    ;; Tweaks for nvidia drivers to work
    (kernel-arguments
     (append-to-default-kernel-arguments
      (list
       "intel_iommu=on"
       "iommu=pt"
       "modprobe.blacklist=nouveau"
       "nvidia-drm.modeset=1"
       )))

    (keyboard-layout
     #;(operating-system-keyboard-layout (syst-base:syst-config))
     (syst-base:keyb-layout))
    (host-name host-edge)
    (users (syst-base:users-config (list
                                    "video"  ; video devices, e.g. webcams
                                    "lp"     ; control bluetooth devices
                                    )))
    (locale "fr_FR.utf8")

;;; Packages installed system-wide. Users can also install packages under their
;;; own account: use 'guix search KEYWORD' to search for packages and 'guix
;;; install PACKAGE' to install a package.
    (packages
     (append
      (list
       ;; backlight and LED brightness control
       brightnessctl)
      (syst-packages-to-install)
      %base-packages))

    (services
     ;; TODO create macros pappend, premove, etc. - parallel processing
     (append
      (modify-services (syst-base:services)
        (openssh-service-type
         config => (openssh-configuration
                    (inherit config)
                    ;; enable forwarding of X11 graphical client connections, so that ssh
                    ;; options -X and -Y work. However this doesn't fix the remote-desktop
                    ;; problem
                    ;; (x11-forwarding? #t)
                    )))

      (list
       (service kmonad-service-type
                (kmonad-configuration
                 (keymaps
                  (list
                   (local-file
                    (user-dotf "/kmonad/kmonad-laptop-fix.kbd"))))))

       (service boltd-service-type)
       (udev-rules-service 'gamingbox thunderbolt-rescan-udev-rule)

       ;; Prepare system environment for NVIDIA driver
       (service nvidia-service-type)

       ;; TODO lightdm doesn't work properly. The login fails
       ;; (service lightdm-service-type
       ;;          (lightdm-configuration
       ;;           (xorg-configuration
       ;;            (xorg-configuration (keyboard-layout (syst-base:keyb-layout))))
       ;;           ;; (allow-empty-passwords? #t)

       ;;           ;; Not encrypted. More modern alternatives are VNC, RDP
       ;;           ;; (xdmcp? #t)

       ;;           ;; should be the TigerVNC for remote desktop access
       ;;           (vnc-server? #t)

       ;;           ;; (vnc-server-command
       ;;           ;;  (file-append tigervnc-server "/bin/Xvnc"
       ;;           ;;               "  -SecurityTypes None"))
       ;;           ;; (seats
       ;;           ;;  (list (lightdm-seat-configuration
       ;;           ;;         (name "*")
       ;;           ;;         (user-session "ratpoison"))))
       ;;           ))

       (service gnome-desktop-service-type) ; Run the GNOME desktop environment

       ;; (service pcscd-service-type)

       (service bluetooth-service-type
                (bluetooth-configuration
                 (auto-enable? #t)))

       (service cups-service-type
                (cups-configuration
                 (web-interface? #t)
                 (extensions
                  (list cups-filters hplip-minimal))))

       ;; Use this when testing '[PATCH] doc: Improve VNC Services section.'
       ;; https://issues.guix.gnu.org/68453
       ;; (service xvnc-service-type (xvnc-configuration (display-number 5)))
       (service xvnc-service-type
                (xvnc-configuration
                 (display-number 5)
                 (geometry    ;; default: "1024x768"
                  "1920x1080"
                  ;; "2880x1620"
                  ;; "2880x1800"
                  ;; "2880x1800*"
                  )
                 ;; enable users to log in a desktop session from the login
                 ;; manager screen
                 (xdmcp? #t)  ;; default: #f
                 (inetd? #t)  ;; default: #f
                 ))

       ;; udev - Userspace Device
       (udev-rules-service 'mtp libmtp) ;; mtp - Media Transfer Protocol
       (udev-rules-service 'android android-udev-rules
                           #:groups '("adbusers"))

       ;; On trusted LANs, start a local substitute server manually with:
       ;;   sudo guix publish --advertise --user=$USER
       ;; The desktop can discover it automatically via (discover? #t).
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
             (local-file "./signing-key.ecke.pub") ; needed!

             ;; siging-key from https://codeberg.org/guix-science/guix-science#readme
             (local-file "./signing-key.guix-science.pub")

             ;; wget https://substitutes.nonguix.org/signing-key.pub -O \
             ;;      signing-key.nonguix.pub
             (local-file "./signing-key.nonguix.pub")
             )
            %default-authorized-guix-keys))))

        ;; GNOME Desktop Manager GDM: graphical user login, display servers
        (gdm-service-type
         config =>
         (gdm-configuration
          (inherit config)
          (auto-suspend? #f)
          ;; No `-nolisten local' as on ecke: GDM starts Xorg via
          ;; `xorg-wrapper', which ignores the xorg-configuration's
          ;; server-arguments (only `xorg-start-command', e.g. for SDDM, uses
          ;; them).

          ;; See the warning above in the xvnc-configuration
          (xdmcp? #t)))
        ;; (delete gdm-service-type)
        )))

;;; See
;;; https://guix.gnu.org/manual/en/html_node/Bootloader-Configuration.html
;;; https://www.gnu.org/software/grub/manual/grub/html_node/Invoking-grub_002dinstall.html#Invoking-grub_002dinstall
;;; https://github.com/babariviere/dotfiles/blob/guix/baba/bootloader/grub.scm
    (bootloader
     (bootloader-configuration
      (bootloader grub-efi-bootloader)
      (targets (list "/boot/efi"))
      ;; keyboard-layout for the GRUB
      (keyboard-layout keyboard-layout)
      (menu-entries
       (list
        ;; sudo rg vmlinuz </path/to>/boot/grub/grub.cfg | head
        (let [(linux-version "7.3.0-15")]
          (menu-entry
           (label "Ubuntu 26.10")
           (linux (format #f "/boot/vmlinuz-~a-generic" linux-version))
           (linux-arguments
            '("root=UUID=c99384b9-1611-4318-a2d0-705e9b0c9007"
              "ro"     ; mount the root disk read only
              "quiet"  ; don't display console messages
              "splash" ; show a graphical "splash" screen while booting
              ))
           (initrd (format #f "/boot/initrd.img-~a-generic" linux-version))))

        ;; sudo rg vmlinuz /run/media/bost/9025de3c-*/boot/grub/grub.cfg | head
        (let [(linux-version "6.8.0-155")]
          (menu-entry
           (label "Linux Mint 22.3 zena")
           (linux (format #f "/boot/vmlinuz-~a-generic" linux-version))
           (linux-arguments
            '("root=UUID=9025de3c-129b-46fe-bcde-4917d304e4ab"
              "ro"     ; mount the root disk read only
              "quiet"  ; don't display console messages
              "splash" ; show a graphical "splash" screen while booting
              ))
           (initrd (format #f "/boot/initrd.img-~a-generic" linux-version))))
        ))))

;;; The list of file systems that get "mounted". The unique file system
;;; identifiers there ("UUIDs") can be obtained by running 'blkid' in a
;;; terminal.
    (file-systems
     (cons* (file-system
              (mount-point "/boot/efi")
              (device (uuid "2A99-FCA1" 'fat32))
              (type "vfat"))
            (file-system
              (mount-point "/")
              (device (uuid "61048634-de01-4e76-ae08-4e1ae09b63f5" 'ext4))
              (type "ext4"))
            %base-file-systems))

    (swap-devices (list
                   (swap-space
                    (target (uuid "875b3ddd-1d5a-4358-9285-b6fbf4007d15")))))))

(module-evaluated)

syst-config ;; operating-system (or image) must be returned
