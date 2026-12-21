;;; Package Repository for GNU Guix
;;; Copyright © 2025 Franz Geffke <mail@gofranz.com>

(define-module (px packages music)
  #:use-module (gnu packages base)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages cups)
  #:use-module (gnu packages datastructures)
  #:use-module (gnu packages elf)
  #:use-module (gnu packages fcitx5)
  #:use-module (gnu packages fontutils)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages llvm)
  #:use-module (gnu packages music)
  #:use-module (gnu packages nss)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages pulseaudio)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages rust)
  #:use-module (gnu packages vulkan)
  #:use-module (gnu packages web)
  #:use-module (gnu packages xdisorg)
  #:use-module (gnu packages xml)
  #:use-module (gnu packages xorg)
  #:use-module (guix build-system cargo)
  #:use-module (guix build-system gnu)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (nonguix licenses)
  #:use-module (px self))

(define-public strawberry
  (package
    (inherit (@ (gnu packages music) strawberry))
    (name "strawberry")
    (version "1.2.31")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/strawberrymusicplayer/strawberry")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "03aq9aa4avpkk6gbz8vy8rb3583wd04f3lhkb2rpk131lxlr3njk"))))
    (arguments
     (substitute-keyword-arguments
         (package-arguments (@ (gnu packages music) strawberry))
       ((#:phases phases)
        #~(modify-phases #$phases
            ;; The waveform tests added in 1.2.20 include
            ;; <gst/app/gstappsink.h> but the test targets only link
            ;; gstreamer-base, not gstreamer-app.
            (add-after 'unpack 'fix-test-gstreamer-app
              (lambda _
                (substitute* "tests/CMakeLists.txt"
                  (("PkgConfig::GSTREAMER_BASE")
                   "PkgConfig::GSTREAMER_BASE\n  PkgConfig::GSTREAMER_APP"))))))))
    (inputs
     (modify-inputs (package-inputs (@ (gnu packages music) strawberry))
       (append kdsingleapplication
               (@ (gnu packages music) libgpod)
               rapidjson
               sparsehash
               (@ (gnu packages freedesktop) uchardet)
               libsecret)))))

(define-public tidal-hifi
  (package
    (name "tidal-hifi")
    (version "9.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (let ((base-version (car (string-split version #\-))))
              (string-append
               "https://github.com/Mastermindzh/tidal-hifi/releases/download/"
               version "/tidal-hifi_" base-version "_amd64.deb")))
       (sha256
        (base32 "11qmfwg0pz3g9v2q2f4yg4fw5pv8c44v36l4f0crgx3iny6z2r8a"))))
    (supported-systems '("x86_64-linux"))
    (build-system gnu-build-system)
    (arguments
     (list
      #:validate-runpath? #f
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda* (#:key inputs #:allow-other-keys)
              (invoke "ar" "x" #$source)
              (invoke "tar" "xf" "data.tar.xz")))
          (delete 'configure)
          (delete 'build)
          (delete 'check)
          (replace 'install
            (lambda* (#:key outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (bin (string-append out "/bin"))
                     (lib (string-append out "/lib/tidal-hifi"))
                     (share (string-append out "/share")))
                ;; Install the main application
                (copy-recursively "opt/tidal-hifi" lib)
                ;; Create bin directory and symlink
                (mkdir-p bin)
                (symlink (string-append lib "/tidal-hifi")
                         (string-append bin "/tidal-hifi"))
                ;; Install desktop file and icons
                (copy-recursively "usr/share" share)
                ;; Patch desktop file to use correct exec path
                (substitute* (string-append share "/applications/tidal-hifi.desktop")
                  (("/opt/tidal-hifi/tidal-hifi")
                   (string-append out "/bin/tidal-hifi"))))))
          (add-after 'install 'patchelf
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (lib (string-append out "/lib/tidal-hifi"))
                     (ld-so (search-input-file inputs "/lib/ld-linux-x86-64.so.2")))
                ;; Patch the main binary with correct interpreter
                (invoke "patchelf" "--set-interpreter" ld-so
                        (string-append lib "/tidal-hifi"))
                ;; Patch bundled libraries
                (for-each
                 (lambda (lib-file)
                   (system* "patchelf" "--set-rpath"
                           (string-append lib ":" (dirname lib-file))
                           lib-file))
                 (find-files lib "\\.so")))))
          (add-after 'patchelf 'wrap
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (use-modules (guix build utils))
              (let* ((out (assoc-ref outputs "out"))
                     (bin (string-append out "/bin"))
                     (lib (string-append out "/lib/tidal-hifi"))
                     (libs (list
                            #$(this-package-input "alsa-lib")
                            #$(this-package-input "at-spi2-core")
                            #$(this-package-input "cairo")
                            #$(this-package-input "cups")
                            #$(this-package-input "dbus")
                            #$(this-package-input "eudev")
                            #$(this-package-input "expat")
                            #$(this-package-input "glib")
                            #$(this-package-input "gtk+")
                            #$(this-package-input "libdrm")
                            #$(this-package-input "libx11")
                            #$(this-package-input "libxcb")
                            #$(this-package-input "libxcomposite")
                            #$(this-package-input "libxdamage")
                            #$(this-package-input "libxext")
                            #$(this-package-input "libxfixes")
                            #$(this-package-input "libxkbcommon")
                            #$(this-package-input "libxrandr")
                            #$(this-package-input "mesa")
                            #$(this-package-input "nspr")
                            #$(this-package-input "nss")
                            #$(this-package-input "pango")
                            #$(this-package-input "pulseaudio")))
                     (ld-lib-path (string-join
                                   (append
                                    ;; Add the app directory for bundled libs
                                    (list lib)
                                    ;; Add gcc lib
                                    (list (string-append #$gcc:lib "/lib"))
                                    ;; Add all input library paths
                                    (map (lambda (pkg)
                                          (string-append pkg "/lib"))
                                        libs)
                                    ;; Add NSS subdirectory specifically
                                    (list (string-append #$(this-package-input "nss") "/lib/nss")
                                          (string-append #$(this-package-input "nspr") "/lib/nspr")))
                                   ":")))
                (wrap-program (string-append bin "/tidal-hifi")
                  `("LD_LIBRARY_PATH" ":" prefix (,ld-lib-path)))))))))
    (native-inputs
     (list binutils                      ; for ar
           patchelf
           tar
           xz))
    (inputs
     (list `(,gcc "lib")
           alsa-lib
           at-spi2-core
           cairo
           cups
           dbus
           eudev
           expat
           glib
           gtk+
           libdrm
           libx11
           libxcb
           libxcomposite
           libxdamage
           libxext
           libxfixes
           libxkbcommon
           libxrandr
           mesa
           nspr
           nss
           pango
           pulseaudio))
    (home-page "https://github.com/Mastermindzh/tidal-hifi")
    (synopsis "High fidelity TIDAL music streaming client")
    (description
     "TIDAL Hi-Fi is an Electron-based desktop application that provides
a high-fidelity music streaming experience for TIDAL.  It supports Widevine
DRM for high-quality audio playback and includes features like custom themes,
Discord integration, and media key support.")
    (license license:expat)))

(define-public spotifast
  (package
    (name "spotifast")
    (version "0.18.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/crmne/spotifast")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0jyhllcy6jqn4sa49v32pwhjqv0nwpkf4d605ry1xn5nxmfzvlj9"))))
    (build-system cargo-build-system)
    (arguments
     (list
      #:install-source? #f
      #:tests? #f
      #:rust rust-1.95
      ;; milkdrop builds a bundled static libprojectM.
      #:cargo-build-flags
      ''("--release" "--ignore-rust-version" "--no-default-features")
      #:phases
      #~(modify-phases %standard-phases
          ;; Workspace git checkouts are not vendored; build them as path
          ;; dependencies instead.
          (add-after 'configure 'use-git-checkouts
            (lambda* (#:key inputs #:allow-other-keys)
              (define (checkout repo prefix)
                (let ((src (car (filter
                                 (lambda (dir)
                                   (let ((base (strip-store-file-name dir)))
                                     (and (string-prefix? prefix base)
                                          (string-suffix? "-checkout" base))))
                                 (map cdr inputs))))
                      (dst (string-append "guix-git/" repo)))
                  (copy-recursively src dst #:keep-permissions? #f)))
              (checkout "egui" "rust-egui-0.38.0")
              (checkout "fastframe" "rust-fastframe-text-0.19.0")
              (checkout "winit" "rust-winit-0.30.13")
              (checkout "librespot" "rust-librespot-core-0.8.0")
              (checkout "hyper-proxy2" "rust-hyper-proxy2-0.1.0")
              (checkout "projectm-rs" "rust-projectm-sys-1.2.3")
              (checkout "cpal" "rust-cpal-0.18.2")
              (substitute* "guix-git/egui/Cargo.toml"
                (("^winit = \\{ git = \"[^\"]+\", rev = \"[^\"]+\"")
                 "winit = { path = \"../winit\""))
              (substitute* "guix-git/fastframe/crates/fastframe-audio/Cargo.toml"
                (("^cpal = \\{ git = \"[^\"]+\", rev = \"[^\"]+\"")
                 "cpal = { path = \"../../../cpal\""))
              (substitute* "Cargo.toml"
                (("^(fastframe-[a-z0-9-]+) = \\{ git = \"[^\"]+\", tag = \"[^\"]+\""
                  _ name)
                 (string-append name " = { path = \"guix-git/fastframe/crates/"
                                name "\""))
                (("^(ecolor|eframe|egui|egui-wgpu|egui-winit|egui_extras|egui_glow|emath|epaint|epaint_default_fonts) = \\{ git = [^}]+\\}"
                  _ name)
                 (string-append name " = { path = \"guix-git/egui/crates/"
                                name "\" }"))
                (("^librespot-([a-z]+) = \\{ git = [^}]+\\}" _ name)
                 (string-append "librespot-" name
                                " = { path = \"guix-git/librespot/" name "\" }"))
                (("^winit = \\{ git = [^}]+\\}")
                 "winit = { path = \"guix-git/winit\" }")
                (("^hyper-proxy2 = \\{ git = [^}]+\\}")
                 "hyper-proxy2 = { path = \"guix-git/hyper-proxy2\" }")
                (("^cpal = \\{ git = [^}]+\\}")
                 "cpal = { path = \"guix-git/cpal\" }")
                (("^projectm-sys = \\{ git = [^}]+\\}")
                 "projectm-sys = { path = \"guix-git/projectm-rs/projectm-sys\" }"))))
          (replace 'install
            (lambda _
              (install-file "target/release/spotifast"
                            (string-append #$output "/bin"))
              (install-file "packaging/applications/spotifast.desktop"
                            (string-append #$output "/share/applications"))
              (install-file "packaging/icons/spotifast.svg"
                            (string-append #$output
                                           "/share/icons/hicolor/scalable/apps"))))
          (add-after 'install 'wrap-program
            (lambda* (#:key inputs #:allow-other-keys)
              (wrap-program (string-append #$output "/bin/spotifast")
                `("LD_LIBRARY_PATH" ":" prefix
                  ,(map (lambda (lib)
                          (string-append (assoc-ref inputs lib) "/lib"))
                        '("mesa" "libxkbcommon" "wayland"
                          "libx11" "libxcursor" "libxi" "libxrandr")))))))))
    (native-inputs (list clang pkg-config))
    (inputs
     (cons* alsa-lib
            dbus
            libx11
            libxcursor
            libxi
            libxkbcommon
            libxrandr
            mesa
            pipewire
            pulseaudio
            wayland
            (px-cargo-inputs 'spotifast)))
    (home-page "https://spotifast.rocks")
    (synopsis "Native Spotify client")
    (description
     "Spotifast is a Spotify client written in Rust with egui.  It plays
music through librespot, integrates with MPRIS and the system tray, and has
no browser engine.  Playback requires a Spotify Premium account.")
    (license license:expat)))

(define-public bitwig-studio
  (package
    (name "bitwig-studio")
    (version "6.1.10")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://www.bitwig.com/dl/Bitwig%20Studio/" version
             "/installer_linux/"))
       (file-name (string-append name "-" version ".deb"))
       (sha256
        (base32 "1s0hxcr9nxw7ksi815g0f3mdz34bf9qi90rxk689ar3q6rc5h3wz"))))
    (supported-systems '("x86_64-linux"))
    (build-system gnu-build-system)
    (arguments
     (list
      #:validate-runpath? #f
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda* (#:key inputs #:allow-other-keys)
              (invoke "ar" "x" #$source)
              (invoke "tar" "xf" "data.tar.zst")))
          (delete 'configure)
          (delete 'build)
          (delete 'check)
          (replace 'install
            (lambda* (#:key outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (lib (string-append out "/lib/bitwig-studio"))
                     (bin (string-append out "/bin"))
                     (share (string-append out "/share")))
                ;; Install main application
                (copy-recursively "opt/bitwig-studio" lib)
                ;; Create bin symlink
                (mkdir-p bin)
                (symlink (string-append lib "/bitwig-studio")
                         (string-append bin "/bitwig-studio"))
                ;; Install desktop file, icons, mime, metainfo
                (copy-recursively "usr/share" share)
                ;; Fix desktop file
                (substitute* (string-append share
                              "/applications/com.bitwig.BitwigStudio.desktop")
                  (("Exec=bitwig-studio")
                   (string-append "Exec=" out "/bin/bitwig-studio"))))))
          (add-after 'install 'patchelf
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (lib (string-append out "/lib/bitwig-studio"))
                     (ld-so (search-input-file inputs "/lib/ld-linux-x86-64.so.2")))
                ;; Patch main launcher and BitwigStudio
                (for-each
                 (lambda (binary)
                   (invoke "patchelf" "--set-interpreter" ld-so
                           (string-append lib "/" binary)))
                 '("bitwig-studio"
                   "BitwigStudio"
                   "bin/BitwigAudioEngine-X64-AVX2"
                   "bin/BitwigPluginHost-X64-AVX2"
                   "bin/BitwigPluginHost-X86-AVX2"
                   "bin/BitwigVampHost"
                   "bin/show-splash-gtk"
                   "bin/show-file-dialog-gtk3"
                   "bin/ffmpeg"
                   "bin/ffprobe"
                   "lib/jre/bin/java"))
                ;; Patch .so files
                (for-each
                 (lambda (so-file)
                   (system* "patchelf" "--set-rpath"
                            (string-append lib ":" (dirname so-file))
                            so-file))
                 (find-files lib "\\.so")))))
          (add-after 'patchelf 'wrap
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (lib (string-append out "/lib/bitwig-studio"))
                     (libs (list
                            #$(this-package-input "alsa-lib")
                            #$(this-package-input "at-spi2-core")
                            #$(this-package-input "cairo")
                            #$(this-package-input "eudev")
                            #$(this-package-input "fontconfig-minimal")
                            #$(this-package-input "freetype")
                            #$(this-package-input "gdk-pixbuf")
                            #$(this-package-input "glib")
                            #$(this-package-input "gtk+")
                            #$(this-package-input "harfbuzz")
                            #$(this-package-input "libglvnd")
                            #$(this-package-input "libx11")
                            #$(this-package-input "libxcb")
                            #$(this-package-input "libxcursor")
                            #$(this-package-input "libxrender")
                            #$(this-package-input "libxkbcommon")
                            #$(this-package-input "mesa")
                            #$(this-package-input "pango")
                            #$(this-package-input "pipewire")
                            #$(this-package-input "vulkan-loader")
                            #$(this-package-input "xcb-util")
                            #$(this-package-input "xcb-util-wm")
                            #$(this-package-input "zlib")))
                     (ld-lib-path (string-join
                                   (append
                                    (list lib
                                          (string-append lib "/bin")
                                          (string-append lib "/lib/jre/lib")
                                          (string-append lib "/lib/jre/lib/server")
                                          (string-append lib "/lib/bitwig-studio"))
                                    (list (dirname
                                           (search-input-file
                                            inputs "/lib/libstdc++.so.6")))
                                    (map (lambda (pkg)
                                           (string-append pkg "/lib"))
                                         libs))
                                   ":")))
                ;; The launcher drops LD_LIBRARY_PATH for the processes it
                ;; starts.
                (for-each
                 (lambda (binary)
                   (invoke "patchelf" "--force-rpath" "--set-rpath" ld-lib-path
                           (string-append lib "/" binary)))
                 '("BitwigStudio"
                   "bin/BitwigAudioEngine-X64-AVX2"
                   "bin/BitwigPluginHost-X64-AVX2"
                   "bin/BitwigPluginHost-X86-AVX2"
                   "bin/BitwigVampHost"
                   "bin/show-splash-gtk"
                   "bin/show-file-dialog-gtk3"
                   "bin/ffmpeg"
                   "bin/ffprobe"
                   "lib/jre/bin/java"))
                (wrap-program (string-append lib "/bitwig-studio")
                  `("LD_LIBRARY_PATH" ":" prefix (,ld-lib-path))
                  `("FONTCONFIG_PATH" ":" prefix
                    (,(string-append #$(this-package-input "fontconfig-minimal")
                                     "/etc/fonts"))))))))))
    (native-inputs
     (list binutils
           patchelf
           tar
           zstd))
    (inputs
     (list `(,gcc "lib")
           alsa-lib
           at-spi2-core
           cairo
           eudev
           fontconfig
           freetype
           gdk-pixbuf
           glib
           gtk+
           harfbuzz
           libglvnd
           libx11
           libxcb
           libxcursor
           libxkbcommon
           libxrender
           mesa
           pango
           pipewire
           vulkan-loader
           xcb-imdkit
           xcb-util
           xcb-util-wm
           zlib))
    (home-page "https://www.bitwig.com/")
    (synopsis "Music production and performance system")
    (description
     "Bitwig Studio is a digital audio workstation for music production,
remixing, and performance. It features flexible editing tools, a modular
sound design environment, and support for VST/CLAP plugins with a focus
on a fast, non-linear workflow.")
    (license (nonfree
              "https://www.bitwig.com/eula/"))))
