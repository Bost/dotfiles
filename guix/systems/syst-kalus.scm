(define-module (syst-kalus)
  #:use-module ((syst-base) #:prefix syst-base:)
  #:use-module (kernel-utils)          ; append-to-default-kernel-arguments
  #:use-module (dotf settings)
  #:use-module (bost common utils)
  #:use-module (dotf memo)
  #:use-module (dotf config packages kalus) ; kalus-system-packages
  #:use-module (gnu)
  #:use-module (guix modules)
  #:use-module (guix)                  ; package-version
  )

(use-service-modules ; no need to write: #:use-module (gnu services <module>)
 desktop        ; sane-service-type
 ;; networking   ; network-manager-service-type, wpa-supplicant-service-type
 ;; ssh          ; openssh-service-type
 )

;; (use-package-modules ; no need to write: #:use-module (gnu packages <module>)
;;  ssh             ;; openssh-sans-x
;;  )

(define m (module-name-for-logging))
(evaluating-module)

(define-public syst-config
  (operating-system
    (inherit (syst-base:syst-config))
    (keyboard-layout
     (keyboard-layout "us" "altgr-intl"))
    (host-name host-kalus)
    (users (syst-base:users-config))

    ;; No wireless: the drivers of the built-in Intel WiFi/Bluetooth card
    ;; (AX201) stay unloaded. Check after a reboot, both print nothing:
    ;;   lsmod | grep --extended-regexp 'iwlwifi|btusb'
    (kernel-arguments
     (append-to-default-kernel-arguments
      (list "modprobe.blacklist=iwlwifi,btusb")))

;;; Packages installed system-wide. Users can also install packages under their
;;; own account: use 'guix search KEYWORD' to search for packages and 'guix
;;; install PACKAGE' to install a package.
;;;
;;; Install git & rsync system-wide to be able to git-clone / rsync the dotfiles
;;;
;;; Shared with the guix shell container emulating kalus.
    (packages (kalus-system-packages))

    (services
     (cons*
      ;; ;; To update, uncomment these two services and `networking' in
      ;; ;; `use-service-modules' above. While enabled, NetworkManager
      ;; autoconnects any saved profile at boot.
      ;; (service network-manager-service-type)
      ;; ;; Prevent error ... 'NetworkManager' requires 'wireless-daemon' ...
      ;; (service wpa-supplicant-service-type)
      ;;
      ;; ;; sshd is needed only for initial machine setup and update. To enable
      ;; ;; it, also uncomment `ssh' in `use-service-modules' and the whole
      ;; ;; `use-package-modules' (for `openssh-sans-x') above.
      ;; (service
      ;;  openssh-service-type
      ;;  (openssh-configuration
      ;;    (openssh openssh-sans-x)
      ;;    (password-authentication? #false)
      ;;    (authorized-keys
      ;;     ;; Assuming the local-file exists under given path, e.g. it was
      ;;     ;; transferred by `ssh-copy-id` at some point in the past.
      ;;     `((,user
      ;;        ,(local-file (string-append home "/.ssh/authorized_keys")))))))
      ;; Scanner udev rules and the "scanner" group, see `users-config'
      (service sane-service-type)
      %base-services))

;;; See
;;; https://guix.gnu.org/manual/en/html_node/Bootloader-Configuration.html
;;; https://www.gnu.org/software/grub/manual/grub/html_node/Invoking-grub_002dinstall.html#Invoking-grub_002dinstall
;;; https://github.com/babariviere/dotfiles/blob/guix/baba/bootloader/grub.scm
    (bootloader
      (bootloader-configuration
        (bootloader grub-efi-bootloader)
        (targets (list "/boot/efi"))
        ;; keyboard-layout for the GRUB
        (keyboard-layout keyboard-layout)))

;;; The list of file systems that get "mounted". The unique file system
;;; identifiers there ("UUIDs") can be obtained by running 'blkid' in a
;;; terminal.
    (file-systems
     (cons*
      (file-system
        (mount-point "/boot/efi")
        (device (uuid "C433-B4CD" 'fat32))
        (type "vfat"))
      (file-system
        (mount-point "/")
        (device (uuid "16e81bde-2975-4814-aef9-9d06484dd5e2" 'ext4))
        (type "ext4"))
      %base-file-systems))
    (swap-devices (list
                   (swap-space
                     (target (uuid "566ddff0-d6ee-4d7e-8cc9-ec273120617e")))))))

(module-evaluated)

syst-config ;; operating-system (or image) must be returned
