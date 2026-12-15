;;; Package Repository for GNU Guix
;;; Copyright © 2026 Franz Geffke <mail@gofranz.com>

(define-module (px packages gnome)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix utils)
  #:use-module (guix build-system meson)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages pkg-config)
  #:export (gdm/greeter-mode))

;; See KNOWN_ISSUES.md; drop both once the upstream GDM greeter is fixed.
(define gnome-session-shepherd/greeter-mode
  (hidden-package
   (package
     (inherit gnome-session-shepherd)
     (source
      (origin
        (inherit (package-source gnome-session-shepherd))
        (patches
         (list (local-file
                "patches/gnome-session-shepherd-honor-session-mode.patch")))))
     (arguments
      (substitute-keyword-arguments (package-arguments gnome-session-shepherd)
        ((#:phases phases)
         #~(modify-phases #$phases
             (add-after 'wrap-scripts 'wrap-schemas
               (lambda* (#:key inputs #:allow-other-keys)
                 (substitute* (map (lambda (script)
                                     (string-append #$output "/bin/" script))
                                   '("gnome-session" "gnome-session-leader"
                                     "gherd"))
                   (("^exec -a" all)
                    (string-append
                     "export XDG_DATA_DIRS=\""
                     (assoc-ref inputs "gsettings-desktop-schemas")
                     "/share${XDG_DATA_DIRS:+:}$XDG_DATA_DIRS\"\n"
                     all))))))))))))

(define gdm/greeter-mode
  (hidden-package
   ((package-input-rewriting
     `((,gnome-session-shepherd . ,gnome-session-shepherd/greeter-mode)))
    gdm)))

(define-public libmks
  (package
    (name "libmks")
    (version "0.1.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.gnome.org/GNOME/libmks.git")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1sx3i0lj2r04pnqj1vrir4lrcr633gqc74r7zr0xq3q6kk90k5j0"))))
    (build-system meson-build-system)
    (arguments
     (list
      #:glib-or-gtk? #t
      #:configure-flags
      #~(list "-Dinstall-tools=true" "-Dintrospection=enabled")))
    (native-inputs
     (list `(,glib "bin") gobject-introspection pkg-config vala))
    (inputs (list libepoxy))
    (propagated-inputs (list glib gtk))
    (home-page "https://gitlab.gnome.org/GNOME/libmks")
    (synopsis "Mouse, keyboard and screen for QEMU")
    (description
     "libmks connects to QEMU over its D-Bus display interface and provides
GTK 4 widgets and paintables to show a virtual machine's screen and forward
mouse, keyboard and touch input to it.")
    (license license:lgpl2.1+)))
