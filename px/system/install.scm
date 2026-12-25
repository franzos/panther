;; PantherX disk image configuration file
;;
;; Generate a bootable image (e.g. for USB sticks, etc.) with:
;; $ guix system image --image-type=iso9660 px/system/install.scm
;; Using Guix time-machine
;; $ guix time-machine --channels=/path/to/channels.scm -- system image --image-type=iso9660 px/system/install.scm
;; Flash to USB stick (e.g. /dev/sdb) with:
;; $ dd if=/path/to/disk-image of=/dev/sdb bs=4M status=progress oflag=sync

(define-module (px system install)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages vim)
  #:use-module (gnu packages libusb)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (gnu system)
  #:use-module (gnu system install)
  #:use-module (guix gexp)
  #:use-module (nongnu packages linux)
  #:use-module (px packages setup)
  #:use-module (px system common)
  #:use-module (srfi srfi-1)
  #:export (px-installation-os))

(define %issue
  ;; Greeting.
  "
\x1b[1;37mThis is a PantherX OS installation image.\x1b[0m
\x1b[1;37mVisit wiki.pantherx.org for more information.\x1b[0m

\x1b[1;33mStart with: guix-install\x1b[0m

")

(define %px-install-login
  ;; tty1 login program: run the CLI installer, then drop to a shell.
  (program-file
   "px-install-login"
   #~(let* ((bash #$(file-append bash "/bin/bash"))
            (env #$(file-append coreutils "/bin/env"))
            ;; Guile 3.0.9's system* leaves SIGINT ignored in the child.
            (run (lambda args
                   (apply system* env "--default-signal=INT,QUIT" bash args))))
       (let loop ()
         (run "-lc" "exec guix-install")
         (display "\n  Start the installer again with:  guix-install\n\n")
         (force-output)
         (run "-l")
         (loop)))))

(define %upstream-services
  ;; Upstream's 'guix-system-installer' command pulls in its own build of Guix.
  (remove (lambda (service)
            (eq? 'installer-program-profile
                 (service-type-name (service-kind service))))
          (operating-system-user-services installation-os)))

(define px-installation-os
  (operating-system
    (inherit installation-os)
    (host-name "panther")
    (kernel linux-lts)
    ;; Upstream blacklists amdgpu and radeon, which don't work without the
    ;; firmware below.
    (kernel-arguments '("quiet"))
    (firmware (cons linux-firmware %base-firmware))

    (issue %issue)

    (packages (cons* guix-install
                     wpa-supplicant                  ;; Wi-Fi connection via CLI
                     libimobiledevice                ;; iPhone USB tethering
                     neovim                          ;; Editing
                     (operating-system-packages installation-os)))
    (services
     (modify-services %upstream-services
       (kmscon-service-type
        config => (kmscon-configuration
                   (inherit config)
                   (login-program %px-install-login)))
       (guix-service-type
        config => (pantherx-guix-configuration config))))))

px-installation-os
