;;; Package Repository for GNU Guix
;;; Copyright © 2026 Franz Geffke <mail@gofranz.com>

(define-module (px packages gnome)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix gexp)
  #:use-module (guix download)
  #:use-module (guix git-download)
  #:use-module (guix utils)
  #:use-module (guix build-system meson)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages gstreamer)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages python)
  #:export (gdm/greeter-mode))

;; See KNOWN_ISSUES.md; drop both once the upstream GDM greeter is fixed.
(define gnome-session-shepherd/greeter-mode
  (hidden-package
   (package
     (inherit gnome-session-shepherd)
     (name "gnome-session-shepherd-greeter-mode")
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
             ;; GDM is in the system profile and defaults to a session called
             ;; "gnome" whenever there is one.
             (add-after 'install 'delete-session-entry
               (lambda _
                 (delete-file (string-append
                               #$output "/share/wayland-sessions/gnome.desktop"))))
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

;; Its own name, because GNOME's package set puts the stock gdm in the same profile.
(define gdm/greeter-mode
  (hidden-package
   (package
     (inherit ((package-input-rewriting
                `((,gnome-session-shepherd . ,gnome-session-shepherd/greeter-mode)))
               gdm))
     (name "gdm-greeter-mode"))))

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

;; GLib 2.88 for libmks-next.  Its consumers build against it; the rest of
;; their closure gets it grafted in place of the Guix GLib.
(define glib-next
  (hidden-package
   (package
     (inherit glib)
     (version "2.88.4")
     (source
      (origin
        (inherit (package-source glib))
        (uri (string-append "mirror://gnome/sources/glib/"
                            (version-major+minor version)
                            "/glib-" version ".tar.xz"))
        (sha256
         (base32 "1a65n4r16bb7r78zz2f7kz331kqgrs1phaddj4izx49g7fgidz95")))))))

;; libmks-next needs libdex >= 1.2 with D-Bus support.
(define libdex-next
  (hidden-package
   (package
     (inherit libdex)
     (version "1.2.1")
     (source
      (origin
        (method url-fetch)
        (uri (string-append "mirror://gnome/sources/libdex/"
                            (version-major+minor version)
                            "/libdex-" version ".tar.xz"))
        (sha256
         (base32 "0vxsdjc3hcmldx5ah0rl0rdhqiq59855akqp77g2d9rzsiqp8284"))))
     (arguments
      (list
       #:configure-flags #~'("-Ddocs=true" "-Dgdbus=enabled")
       #:phases
       #~(modify-phases %standard-phases
           ;; test-dbus spawns a message bus, which needs a machine-id.
           (add-after 'unpack 'skip-dbus-test
             (lambda _
               (substitute* "testsuite/meson.build"
                 (("'disable': not have_gdbus_codegen")
                  "'disable': true")))))))
     (native-inputs
      (modify-inputs (package-native-inputs libdex)
        (prepend `(,glib-next "bin") python-minimal)))
     (inputs
      (modify-inputs (package-inputs libdex)
        (replace "glib" glib-next))))))

(define libmks-next/ungrafted
  (let ((revision "0")
        (commit "103803fc2b581d68cf16918cee9a2fa18b47adcc"))
    (package
      (inherit libmks)
      (name "libmks-next")
      (version (git-version "0.1.5" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://gitlab.gnome.org/GNOME/libmks.git")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0za2v5dc3b9zzqbwq2za3q4z443csqhb5qknbbfapiwjn1gqfpx9"))))
      (native-inputs
       (modify-inputs (package-native-inputs libmks)
         (replace "glib" `(,glib-next "bin"))))
      (inputs '())
      (propagated-inputs
       (list glib-next gst-plugins-base gstreamer gtk libdex-next vte)))))

(define-public libmks-next
  ((package-input-rewriting
    `((,glib . ,(package (inherit glib) (replacement glib-next)))))
   libmks-next/ungrafted))
