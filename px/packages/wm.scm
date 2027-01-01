;;; Package Repository for GNU Guix
;;; Copyright © 2025 Franz Geffke <mail@gofranz.com>

(define-module (px packages wm)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix git-download)
  #:use-module (guix gexp)
  #:use-module (guix utils)
  #:use-module (guix build-system copy)
  #:use-module (guix build-system go)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages golang)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages hardware)
  #:use-module (gnu packages imagemagick)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages llvm)
  #:use-module (gnu packages polkit)
  #:use-module (gnu packages python)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages vulkan)
  #:use-module (gnu packages wget)
  #:use-module ((gnu packages window-management) #:hide (niri))
  #:use-module (gnu packages xdisorg)
  #:use-module (px packages go)
  #:use-module (px self))

;; Guix's niri with a newer version; drop it once Guix has 26.12.
(define-public niri
  (let ((base (@ (gnu packages window-management) niri)))
    (package
      (inherit base)
      (version "26.12")
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/niri-wm/niri")
               (commit (string-append "v" version))))
         (file-name (git-file-name "niri" version))
         (sha256
          (base32 "03fq69qgwhm5jfk18sib5lrvmxjh74mqzw0md1gksa29ldp5nin0"))))
      (arguments
       (substitute-keyword-arguments (package-arguments base)
         ((#:phases phases)
          #~(modify-phases #$phases
              ;; Panic backtraces are empty without symbols.
              (delete 'strip)
              (add-after 'set-environment 'set-version-string
                (lambda _
                  (setenv "NIRI_BUILD_VERSION_STRING" #$version)))
              ;; Both smithay crates vendor the whole repository.
              (add-after 'unpack-rust-crates 'use-smithay-drm-extras-crate
                (lambda _
                  (let ((dir (car (find-files "guix-vendor"
                                              "^rust-smithay-drm-extras-"
                                              #:directories? #t))))
                    (rename-file (string-append dir "/smithay-drm-extras")
                                 "smithay-drm-extras")
                    (delete-file-recursively dir)
                    (rename-file "smithay-drm-extras" dir))))
              (add-after 'install 'install-app-id-files
                (lambda _
                  (let ((share (string-append #$output "/share")))
                    (install-file "resources/rs.bxt.niri.desktop"
                                  (string-append share "/applications"))
                    (install-file "resources/niri.png"
                                  (string-append
                                   share "/icons/hicolor/256x256/apps"))
                    (install-file "resources/niri.svg"
                                  (string-append
                                   share "/icons/hicolor/scalable/apps")))))))))
      (inputs
       (cons* clang-13
              dbus
              libdisplay-info
              libinput-minimal
              libseat
              libxkbcommon
              mesa
              pango
              pipewire
              wayland
              (px-cargo-inputs 'niri))))))

(define-deprecated-package niri-shm niri)

;; Noctalia's fork of Quickshell, adding the ext-background-effect-v1 Wayland
;; protocol and Noctalia-specific build defaults.  Required by noctalia-4.
(define-public noctalia-qs
  (let ((commit "d3e26ccd9eecde9139be00caf5dc2d4260fb31ee")
        (revision "0"))
    (package
      (inherit quickshell)
      (name "noctalia-qs")
      (version (git-version "0.0.12" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/noctalia-dev/noctalia-qs")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "18s6mi934dbq837kfh5pda9az0sb9sm0zlzvidg440rq3wl3xdd4"))))
      (inputs
       (modify-inputs (package-inputs quickshell)
         (append glib polkit vulkan-headers)))
      (home-page "https://github.com/noctalia-dev/noctalia-qs")
      (synopsis "Quickshell fork tailored for Noctalia Shell")
      (description
       "noctalia-qs is a custom fork of Quickshell, the QtQuick-based desktop
shell toolkit, with patches and defaults specific to the Noctalia Shell
ecosystem.  It adds support for the @code{ext-background-effect-v1} Wayland
protocol.  The binary is named @code{quickshell} (with a @code{qs} alias) and
is a drop-in replacement for upstream Quickshell when running Noctalia."))))

(define-public noctalia-4
  (package
    (name "noctalia-4")
    (version "4.7.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/noctalia-dev/noctalia")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0pchvsd89js4q7k10q621w3jqndv6raw6zy0px2b43ygh2kcpk22"))))
    (build-system copy-build-system)
    (arguments
     (list
      #:install-plan
      #~'(("Assets"  "share/noctalia-4/")
          ("Commons" "share/noctalia-4/")
          ("Helpers" "share/noctalia-4/")
          ("Modules" "share/noctalia-4/")
          ("Scripts" "share/noctalia-4/")
          ("Services" "share/noctalia-4/")
          ("Shaders" "share/noctalia-4/")
          ("Widgets" "share/noctalia-4/")
          ("shell.qml" "share/noctalia-4/"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'install-launcher
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (bin (string-append out "/bin"))
                     (share (string-append out "/share/noctalia-4"))
                     (launcher (string-append bin "/noctalia-4"))
                     (path (string-join
                            (map (lambda (pkg)
                                   (string-append (assoc-ref inputs pkg) "/bin"))
                                 '("brightnessctl"
                                   "cliphist"
                                   "ddcutil"
                                   "wlsunset"
                                   "wl-clipboard"
                                   "wlr-randr"
                                   "imagemagick"
                                   "wget"
                                   "python"
                                   "noctalia-qs"))
                            ":")))
                (mkdir-p bin)
                (call-with-output-file launcher
                  (lambda (port)
                    (format port "#!~a
export PATH=~a:$PATH
exec ~a/bin/quickshell -p ~a \"$@\"~%"
                            (string-append (assoc-ref inputs "bash")
                                           "/bin/bash")
                            path
                            (assoc-ref inputs "noctalia-qs")
                            share)))
                (chmod launcher #o755)))))))
    (inputs (list bash-minimal
                  brightnessctl
                  cliphist
                  ddcutil
                  imagemagick
                  noctalia-qs
                  python
                  wget
                  wl-clipboard
                  wlr-randr
                  wlsunset))
    (home-page "https://github.com/noctalia-dev/noctalia")
    (synopsis "Minimal desktop shell for Wayland built on Quickshell")
    (description
     "Noctalia is a minimal desktop shell for Wayland compositors, built on
Quickshell (Qt/QML).  It provides a status bar, panels, application launcher,
notifications, lock screen, idle management, OSD, theming, wallpaper
management, desktop widgets, dock, and multi-monitor support.  Noctalia
natively supports Niri, Hyprland, Sway, Scroll, Labwc and MangoWC.  This is
the v4 line, built on Quickshell; Guix ships the from-scratch C++ rewrite as
@code{noctalia-shell}.")
    (license license:expat)))

(define dux-qml-common
  (let ((commit "cddb8adeba11c4a37baba41ac57869d9c04ac1b5"))
    (origin
      (method git-fetch)
      (uri (git-reference
            (url "https://github.com/duxlabs-dev/dux-qml-common")
            (commit commit)))
      (file-name (git-file-name "dux-qml-common" (string-take commit 7)))
      (sha256
       (base32 "1i0img8b2j74y8ah33vzf18564sgy1dmi9aa97vvq01ykc9pwd8m")))))

(define-public dux-qt-runtime
  ;; The commit of the submodule in dux-shell.
  (let ((commit "3c2ea91334bbedbcc900376b1188d7a99b331ed3"))
    (package
      (inherit quickshell)
      (name "dux-qt-runtime")
      (version "0.4.85")
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/duxlabs-dev/dux-qt-runtime")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0zglxjanwxnxhnldmr4n1gx37rw6mal0gm1mff6ydz12gi67wpv6"))))
      (arguments
       (substitute-keyword-arguments (package-arguments quickshell)
         ((#:configure-flags _)
          #~(list "-DDISTRIBUTOR=GNU Guix"
                  "-DCMAKE_INSTALL_LIBDIR=lib"
                  (string-append "-DGIT_REVISION=" #$commit)))))
      (home-page "https://github.com/duxlabs-dev/dux-qt-runtime")
      (synopsis "Quickshell as a shared library")
      (description
       "dux-qt-runtime is a fork of Quickshell, the QtQuick-based desktop
shell toolkit, built as a shared library.  Applications such as Dux Modular
Shell load it to run their QML interface in their own process."))))

(define-public dux-shell
  (package
    (name "dux-shell")
    (version "2.2.0")
    (source
     (origin
       (method go-fetch-vendored)
       (uri (go-git-reference
             (url "https://github.com/duxlabs-dev/dux-shell")
             (commit (string-append "v" version))
             (sha (base32 "0v1y4plqawbmgmanxqfgswi36vbdv7gjfqxqf3q1qsz1vf1ajxdw"))
             (go go-1.27)
             (subdir "core")))
       (sha256
        (base32 "0fa8rvg1p58iprv3pqfz2zrjq6qg6p2scrp7vhvhr9b8068iwffg"))))
    (build-system go-build-system)
    (arguments
     (list
      #:go go-1.27
      #:import-path "github.com/duxlabs-dev/dux-shell/core"
      #:unpack-path "github.com/duxlabs-dev/dux-shell"
      #:install-source? #f
      #:imported-modules `(,@%go-build-system-modules
                           (guix build qt-utils))
      #:modules '((guix build go-build-system)
                  (guix build qt-utils)
                  (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'use-packaged-runtime
            (lambda* (#:key import-path #:allow-other-keys)
              (substitute* (string-append
                            "src/" import-path "/vendor/github.com/duxlabs-dev"
                            "/dux-go/qtruntime/qtruntime.go")
                (("\\{path: Soname,")
                 (string-append "{path: \""
                                #$(this-package-input "dux-qt-runtime")
                                "/lib/libdux-qt-runtime.so.0\",")))))
          (add-after 'unpack 'unpack-dux-qml-common
            (lambda* (#:key unpack-path #:allow-other-keys)
              (copy-recursively
               #$dux-qml-common
               (string-append "src/" unpack-path "/dux-qml-common"))))
          (replace 'build
            (lambda* (#:key import-path #:allow-other-keys)
              (with-directory-excursion (string-append "src/" import-path)
                (setenv "GO111MODULE" "on")
                (setenv "CGO_ENABLED" "0")
                (invoke "make" "sync-shell")
                (invoke "go" "build" "-mod=vendor" "-trimpath"
                        "-tags" "distro_binary withshell"
                        (string-append "-ldflags=-s -w -X main.Version="
                                       #$version)
                        "-o" "bin/dms" "./cmd/dms"))))
          (replace 'check
            (lambda* (#:key tests? import-path #:allow-other-keys)
              (when tests?
                (with-directory-excursion (string-append "src/" import-path)
                  (substitute* (find-files "internal" "_test\\.go$")
                    (("/bin/sh") (which "sh")))
                  ;; Socket paths in the build directory are too long.
                  (setenv "TMPDIR" "/tmp")
                  ;; These need qtpaths, a Wayland data device or an
                  ;; sd_notify socket.
                  (invoke "go" "test" "-mod=vendor" "./..."
                          "-skip" (string-append
                                   "TestCheckQtPlatformThemePlugin"
                                   "|TestApplyConfigChange_DisableReleasesDataDevice"
                                   "|TestReadinessCancellationDoesNotNotify"))))))
          (replace 'install
            (lambda* (#:key import-path #:allow-other-keys)
              (let* ((src (string-append "src/" import-path "/.."))
                     (dms (string-append #$output "/bin/dms"))
                     (share (string-append #$output "/share")))
                (install-file (string-append src "/core/bin/dms")
                              (dirname dms))
                (for-each
                 (lambda (f)
                   (install-file (string-append src "/assets/" f)
                                 (string-append share "/applications")))
                 '("dms-open.desktop"
                   "dev.duxlabs.shell.desktop"
                   "dev.duxlabs.shell.notepad.desktop"))
                (install-file (string-append src "/assets/dev.duxlabs.shell.svg")
                              (string-append share "/icons/hicolor/scalable/apps"))
                (for-each
                 (lambda (shell file)
                   (mkdir-p (dirname (string-append share file)))
                   (with-output-to-file (string-append share file)
                     (lambda ()
                       (invoke dms "completion" shell))))
                 '("bash" "zsh" "fish")
                 '("/bash-completion/completions/dms"
                   "/zsh/site-functions/_dms"
                   "/fish/vendor_completions.d/dms.fish")))))
          (add-after 'install 'wrap-program
            (lambda* (#:key inputs #:allow-other-keys)
              (wrap-qt-program "dms"
                               #:output #$output
                               #:inputs inputs
                               #:qt-major-version "6"))))))
    (inputs (list bash-minimal
                  dux-qt-runtime
                  qtdeclarative
                  qtsvg
                  qtwayland))
    (home-page "https://duxlabs.dev")
    (synopsis "Desktop shell for Wayland built on Quickshell")
    (description
     "Dux Modular Shell (DMS) is a desktop shell for Wayland compositors such
as Niri, Hyprland, Sway, labwc and MangoWC, built on Quickshell (Qt/QML) with
a Go backend.  It provides a bar, application launcher, notifications, lock
screen, idle management, polkit agent, clipboard history, OSD and theming.
The @command{dms} command embeds the QML shell and starts it with
@command{dms run}.")
    (license license:expat)))
