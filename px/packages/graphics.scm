;;; Package Repository for GNU Guix
;;; Copyright © 2025 Franz Geffke <mail@gofranz.com>

(define-module (px packages graphics)
  #:use-module ((guix licenses)
                #:prefix license:)
  #:use-module (guix download)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (guix gexp)
  #:use-module (guix utils)
  #:use-module (guix build-system cargo)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system meson)
  #:use-module (guix build-system pyproject)
  #:use-module (guix build-system python)
  #:use-module (nonguix build-system binary)
  #:use-module (gnu packages assembly)
  #:use-module ((gnu packages audio) #:select (rubberband))
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module ((gnu packages c) #:select (ispc))
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages compression)
  #:use-module ((gnu packages cpp) #:select (clipper2))
  #:use-module (gnu packages engineering)
  #:use-module (gnu packages fontutils)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gnome)
  #:use-module ((gnu packages graphics) #:select (alembic meshoptimizer openimageio openxr))
  #:use-module (gnu packages gstreamer)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages gettext)
  #:use-module (gnu packages image)
  #:use-module (gnu packages image-processing)
  #:use-module (gnu packages linux)
  #:use-module ((gnu packages oneapi) #:select (onetbb))
  #:use-module (gnu packages pdf)
  #:use-module (gnu packages perl)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages pretty-print)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-build)
  #:use-module (gnu packages python-compression)
  #:use-module (gnu packages python-web)
  #:use-module (gnu packages pulseaudio)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages rust)
  #:use-module (gnu packages sqlite)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages video)
  #:use-module (gnu packages vulkan)
  #:use-module (gnu packages webkit)
  #:use-module (gnu packages xdisorg)
  #:use-module (gnu packages xml)
  #:use-module (gnu packages xorg)
  #:use-module (px packages ai)
  #:use-module (px packages maths)
  #:use-module (px self))

(define python-3.13-wrapper
  (package
    (inherit python-wrapper)
    (name "python-next-wrapper")
    (version (package-version python-3.13))
    (native-search-paths (package-native-search-paths python-3.13))
    (propagated-inputs `(("python" ,python-3.13)))))

(define python-package?
  (let ((build-systems (list pyproject-build-system python-build-system)))
    (lambda (p)
      (memq (package-build-system p) build-systems))))

(define with-python-3.13
  (package-mapping
   (lambda (p)
     (cond
      ((eq? p python) python-3.13)
      ((eq? p python-wrapper) python-3.13-wrapper)
      ((python-package? p)
       (package/inherit p
         (arguments
          (ensure-keyword-arguments (package-arguments p)
                                    `(#:python ,python-3.13-wrapper
                                      #:tests? #f)))
         (propagated-inputs
          ;; urllib3 2 does not need these, and they pull in Rust.
          (modify-inputs (package-propagated-inputs p)
            (delete "python-cryptography" "python-pyopenssl")))))
      (else p)))
   (lambda (p)
     (not (or (python-package? p)
              (eq? p python-setuptools-bootstrap))))))

(define meshoptimizer-shared
  (package
    (inherit meshoptimizer)
    (arguments
     (list #:tests? #f                  ;no tests
           #:configure-flags
           #~(list "-DMESHOPT_BUILD_SHARED_LIBS=ON")))))

;; Installs the CMake config that OpenImageIO 3 looks for.
(define libwebp-with-cmake
  (package
    (inherit libwebp)
    (build-system cmake-build-system)
    (arguments
     (list #:tests? #f                  ;no tests
           #:configure-flags
           #~(list "-DBUILD_SHARED_LIBS=ON")))))

;; Blender's color configuration needs 2.5.
(define opencolorio-2.5
  (package
    (inherit opencolorio)
    (version "2.5.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/AcademySoftwareFoundation/OpenColorIO")
             (commit (string-append "v" version))))
       (file-name (git-file-name "opencolorio" version))
       (sha256
        (base32 "0lrknk66cgpq0vzqibkhlnjk1b20p0dvnm1y03hwxx27sm1mv2vg"))))
    (arguments
     (substitute-keyword-arguments (package-arguments opencolorio)
       ;; The test variants share temporary directories.
       ((#:parallel-tests? _ #f) #f)))))

(define openimageio-3.1
  (package
    (inherit openimageio)
    (version "3.1.16.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/AcademySoftwareFoundation/OpenImageIO")
             (commit (string-append "v" version))))
       (file-name (git-file-name "openimageio" version))
       (sha256
        (base32 "0r5z4i3y9xvl6nq7drp2lrgbhar83fja6aff4s7hm80kscfqk1za"))))
    (arguments
     (list
      #:tests? #f                       ;most need online image data
      #:configure-flags
      #~(list "-DOIIO_BUILD_TESTS=OFF"
              "-DUSE_EXTERNAL_PUGIXML=ON"
              "-DUSE_PYTHON=OFF")))
    (inputs
     (modify-inputs (package-inputs openimageio)
       (delete "boost" "pybind11" "python-wrapper")
       (replace "libwebp" libwebp-with-cmake)
       (replace "opencolorio" opencolorio-2.5)))))

(define draco-with-static-library
  (package
    (inherit draco)
    (arguments
     (substitute-keyword-arguments (package-arguments draco)
       ((#:phases phases)
        ;; The installed CMake config fails when this library is missing.
        #~(modify-phases #$phases
            (delete 'delete-static-lib)))))))

;; Open Image Denoise 2.5 needs 1.30.
(define ispc-1.30
  (package
    (inherit ispc)
    (version "1.30.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ispc/ispc")
             (commit (string-append "v" version))))
       (file-name (git-file-name "ispc" version))
       (sha256
        (base32 "0v2sz4p6x8fhb8swiqkbfd6v46fgs9516ir58axj2z1wqzgqlg0b"))))))

(define-public openimagedenoise
  (package
    (name "openimagedenoise")
    (version "2.5.0")
    (source
     (origin
       ;; The release archive includes the trained weights, the tag does not.
       (method url-fetch)
       (uri (string-append
             "https://github.com/RenderKit/oidn/releases/download/v" version
             "/oidn-" version ".src.tar.gz"))
       (sha256
        (base32 "1k62scz5x0gjcsg2gmff3ncc1spnpsjgn7vhyvah763m49hs9hwn"))
       (modules '((guix build utils)))
       ;; Only the GPU devices use these.
       (snippet
        #~(for-each delete-file-recursively
                    '("external/composable_kernel" "external/cutlass"
                      "external/level_zero")))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (invoke "./oidnTest")))))))
    (native-inputs (list ispc-1.30 python-minimal))
    (inputs (list onetbb))
    (supported-systems '("x86_64-linux" "aarch64-linux"))
    (home-page "https://www.openimagedenoise.org")
    (synopsis "Denoising library for images rendered with ray tracing")
    (description
     "Open Image Denoise removes the noise from images rendered with ray tracing.
Its filters are based on deep learning, and the trained weights are part of the
library.  It works on beauty images and on baked lightmaps, with optional albedo
and normal images to keep detail.  This package runs on the CPU only.")
    (license license:asl2.0)))

(define-public blender
  (let ((base (@ (gnu packages graphics) blender)))
    (package
      (inherit base)
      (version "5.3.1")
      (source
       (origin
         (method url-fetch)
         (uri (string-append "https://download.blender.org/source/blender-"
                             version ".tar.xz"))
         (sha256
          (base32 "0kab8l5i0q6a7j4j712zhcjkihsdzd9mql7mxkpsxwc7asjpjivq"))))
      (arguments
       (substitute-keyword-arguments (package-arguments base)
         ((#:configure-flags _)
          (let ((python-version (version-major+minor
                                 (package-version python-3.13))))
            #~(let ((numpy (string-append #$(this-package-input "python-numpy")
                                          "/lib/python" #$python-version
                                          "/site-packages")))
                (list "-DWITH_DOC_MANPAGE=ON"
                      "-DWITH_GHOST_DBUS_DYNLOAD=OFF"
                      "-DWITH_GHOST_WAYLAND_DYNLOAD=OFF"
                      "-DWITH_INSTALL_PORTABLE=OFF"
                      "-DWITH_JACK=ON"
                      "-DWITH_PYTHON_INSTALL=OFF"
                      "-DWITH_SYSTEM_BULLET=ON"
                      "-DWITH_SYSTEM_FREETYPE=ON"
                      "-DWITH_SYSTEM_GLOG=ON"
                      (string-append "-DPYTHON_VERSION=" #$python-version)
                      (string-append "-DPYTHON_ROOT_DIR="
                                     #$(this-package-input "python"))
                      (string-append "-DPYTHON_NUMPY_PATH=" numpy)
                      (string-append "-DPYTHON_NUMPY_INCLUDE_DIRS=" numpy
                                     "/numpy/_core/include")))))
         ((#:phases phases)
          #~(modify-phases #$phases
              (delete 'install-assets)
              (add-after 'unpack 'fix-vulkan-path
                (lambda* (#:key inputs #:allow-other-keys)
                  (substitute* "extern/volk/volk.c"
                    (("libvulkan\\.so\\.1")
                     (search-input-file inputs "lib/libvulkan.so.1")))))
              (replace 'link-python-binary
                (lambda _
                  (let ((dir (string-append #$output "/share/blender/"
                                            #$(version-major+minor version))))
                    (mkdir-p dir)
                    (symlink #$(this-package-input "python")
                             (string-append dir "/python")))))))))
      (native-inputs
       (modify-inputs (package-native-inputs base)
         (append wayland wayland-protocols)))
      (inputs
       (modify-inputs (package-inputs base)
         (delete "blender-assets" "boost" "glew" "jemalloc" "lzo")
         (replace "eigen" eigen-next)
         (replace "ffmpeg" ffmpeg)
         (replace "opencolorio" opencolorio-2.5)
         (replace "openimageio" openimageio-3.1)
         (replace "python" python-3.13)
         (replace "python-numpy" (with-python-3.13 python-numpy))
         (append alembic
                 ceres-next
                 clipper2
                 dbus
                 draco-with-static-library
                 fmt
                 libharu
                 libspnav
                 libwebp-with-cmake
                 libxfixes
                 libxkbcommon
                 manifold
                 meshoptimizer-shared
                 openimagedenoise
                 openxr
                 pipewire
                 potrace
                 pulseaudio
                 (with-python-3.13 python-cattrs-minimal)
                 (with-python-3.13 python-requests)
                 (with-python-3.13 python-zstandard)
                 rubberband
                 spirv-headers
                 wayland))))))

(define-public rapidraw
  (package
    (name "rapidraw")
    (version "1.7.4")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/CyberTimon/RapidRAW/releases/download/v"
             version "/03_RapidRAW_v" version "_ubuntu-24.04_amd64.deb"))
       (sha256
        (base32 "1gfpyfafj7v3l3763mxn7bxqj7sxvhnifkvv06fr5ikiz3mlzdcn"))))
    (build-system binary-build-system)
    (arguments
     `(#:patchelf-plan `(("usr/bin/RapidRAW"
                          ("glib" "gtk+" "gdk-pixbuf" "cairo"
                           "webkitgtk-for-gtk3" "libsoup" "openssl" "gcc:lib"
                           "vulkan-loader" "mesa" "dbus"))
                         ("usr/lib/RapidRAW/resources/libonnxruntime.so"
                          ("gcc:lib" "glibc"))
                         ("usr/lib/RapidRAW/resources/libonnxruntime_providers_webgpu.so"
                          ("gcc:lib" "glibc"))
                         ("usr/lib/RapidRAW/resources/ffmpeg/libavutil.so.61"
                          ("glibc"))
                         ("usr/lib/RapidRAW/resources/ffmpeg/libavcodec.so.63"
                          ("glibc" ("out" "/lib/RapidRAW/resources/ffmpeg")))
                         ("usr/lib/RapidRAW/gstreamer-1.0/libgsttauriasset.so"
                          ("glibc" "glib" "gstreamer")))
       #:phases
       (modify-phases %standard-phases
         (replace 'unpack
           (lambda* (#:key inputs #:allow-other-keys)
             (invoke "ar" "x" (assoc-ref inputs "source"))
             (invoke "tar" "-xzf" "data.tar.gz")
             (delete-file "control.tar.gz")
             (delete-file "data.tar.gz")
             (delete-file "debian-binary")))
         (add-after 'install 'install-extras
           (lambda* (#:key outputs #:allow-other-keys)
             (let* ((out (assoc-ref outputs "out"))
                    (bin (string-append out "/bin"))
                    (lib (string-append out "/lib/RapidRAW"))
                    (share (string-append out "/share"))
                    (apps (string-append share "/applications"))
                    (icons (string-append share "/icons")))
               ;; Create directories
               (mkdir-p bin)
               (mkdir-p lib)
               (mkdir-p apps)
               ;; Copy resources
               (copy-recursively "usr/lib/RapidRAW" lib)
               ;; Install desktop file
               (copy-file "usr/share/applications/RapidRAW.desktop"
                          (string-append apps "/RapidRAW.desktop"))
               (substitute* (string-append apps "/RapidRAW.desktop")
                 (("Exec=RapidRAW")
                  (string-append "Exec=" out "/bin/rapidraw"))
                 (("Icon=RapidRAW")
                  (string-append "Icon=" out "/share/icons/hicolor/128x128/apps/RapidRAW.png")))
               ;; Install icons
               (copy-recursively "usr/share/icons" icons))))
         (add-after 'install-extras 'create-wrapper
           (lambda* (#:key inputs outputs #:allow-other-keys)
             (let* ((out (assoc-ref outputs "out"))
                    (bin (string-append out "/bin"))
                    (lib (string-append out "/lib/RapidRAW")))
               (wrap-program (string-append out "/usr/bin/RapidRAW")
                 `("LD_LIBRARY_PATH" ":" prefix
                   (,(string-append lib "/resources")
                    ,(string-append (assoc-ref inputs "vulkan-loader") "/lib")
                    ,(string-append (assoc-ref inputs "mesa") "/lib")
                    ,(string-append (assoc-ref inputs "webkitgtk-for-gtk3") "/lib")
                    ,(string-append (assoc-ref inputs "libsoup") "/lib")
                    ,(string-append (assoc-ref inputs "gtk+") "/lib")
                    ,(string-append (assoc-ref inputs "glib") "/lib")
                    ,(string-append (assoc-ref inputs "gdk-pixbuf") "/lib")
                    ,(string-append (assoc-ref inputs "cairo") "/lib")
                    ,(string-append (assoc-ref inputs "openssl") "/lib")
                    ,(string-append (assoc-ref inputs "gcc:lib") "/lib")))
                 ;; Point to hardware GPU Vulkan drivers (exclude llvmpipe)
                 `("VK_ICD_FILENAMES" ":" prefix
                   (,(string-append (assoc-ref inputs "mesa")
                                    "/share/vulkan/icd.d/radeon_icd.x86_64.json")
                    ,(string-append (assoc-ref inputs "mesa")
                                    "/share/vulkan/icd.d/intel_icd.x86_64.json")
                    ,(string-append (assoc-ref inputs "mesa")
                                    "/share/vulkan/icd.d/nouveau_icd.x86_64.json"))))
               ;; Create symlink in bin
               (symlink (string-append out "/usr/bin/RapidRAW")
                        (string-append bin "/rapidraw"))))))))
    (native-inputs `(("binutils" ,binutils)))
    (inputs `(("bash-minimal" ,bash-minimal)
              ("cairo" ,cairo)
              ("dbus" ,dbus)
              ("gdk-pixbuf" ,gdk-pixbuf)
              ("glib" ,glib)
              ("glibc" ,glibc)
              ("gcc:lib" ,gcc "lib")
              ("gstreamer" ,gstreamer)
              ("gtk+" ,gtk+)
              ("libsoup" ,libsoup)
              ("mesa" ,mesa)
              ("openssl" ,openssl)
              ("vulkan-loader" ,vulkan-loader)
              ("webkitgtk-for-gtk3" ,webkitgtk-for-gtk3)))
    (supported-systems '("x86_64-linux"))
    (home-page "https://github.com/CyberTimon/RapidRAW")
    (synopsis "GPU-accelerated RAW image editor")
    (description
     "RapidRAW is a high-performance, non-destructive RAW image editor built
with Rust and Tauri.  It features GPU-accelerated processing via WGPU,
support for various camera RAW formats through the rawler library, and
optional AI-powered features using ONNX Runtime.")
    (license license:agpl3+)))

(define-public vipsdisp
  (package
    (name "vipsdisp")
    (version "4.1.4")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/libvips/vipsdisp/archive/refs/tags/v"
             version ".tar.gz"))
       (sha256
        (base32 "1ky88pvk68sj7pcfh8qda0h3s04pqwdpgsp559s7mpsankja2dw9"))))
    (build-system meson-build-system)
    (arguments
     (list #:glib-or-gtk? #t))
    (native-inputs
     (list `(,glib "bin")
           pkg-config
           python))
    (inputs
     (list gtk
           vips))
    (home-page "https://github.com/libvips/vipsdisp")
    (synopsis "Image viewer for libvips")
    (description
     "Vipsdisp is a lightweight image viewer powered by libvips and GTK4.
It can display very large images quickly and supports a wide range of image
formats including TIFF, PNG, JPEG, RAW, OpenEXR, FITS, and many scientific
and technical formats.  It handles various pixel types from 1-bit mono to
128-bit double precision complex.")
    (license license:expat)))

(define-public oculante
  (package
    (name "oculante")
    (version "0.9.6")
    (source
     (origin
       (method url-fetch)
       (uri (crate-uri "oculante" version))
       (file-name (string-append name "-" version ".tar.gz"))
       (sha256
        (base32 "0lpskr81kcqlf48lvb59kd2hzl8c9ipavfwpy82vp3hidycgsn9v"))))
    (build-system cargo-build-system)
    (arguments
     `(#:install-source? #f
       #:tests? #f
       #:phases
       (modify-phases %standard-phases
         (add-before 'build 'set-cmake-policy
           (lambda _
             ;; Workaround for bundled glslang having old cmake_minimum_required
             (setenv "CMAKE_POLICY_VERSION_MINIMUM" "3.5")))
         (add-before 'build 'use-system-shaderc
           (lambda* (#:key inputs #:allow-other-keys)
             (setenv "SHADERC_LIB_DIR"
                     (string-append (assoc-ref inputs "shaderc") "/lib"))))
         (add-after 'install 'wrap-program
           (lambda* (#:key inputs outputs #:allow-other-keys)
             (let ((out (assoc-ref outputs "out"))
                   (mesa (assoc-ref inputs "mesa"))
                   (vulkan (assoc-ref inputs "vulkan-loader"))
                   (wayland (assoc-ref inputs "wayland"))
                   (libxkbcommon (assoc-ref inputs "libxkbcommon")))
               (wrap-program (string-append out "/bin/oculante")
                 `("LD_LIBRARY_PATH" ":" prefix
                   (,(string-append mesa "/lib")
                    ,(string-append vulkan "/lib")
                    ,(string-append wayland "/lib")
                    ,(string-append libxkbcommon "/lib"))))))))))
    (native-inputs
     (list cmake
           nasm
           perl
           pkg-config))
    (inputs
     (cons* alsa-lib
            expat
            fontconfig
            freetype
            gtk+
            libxcb
            libxkbcommon
            mesa
            shaderc
            vulkan-loader
            wayland
            `(,zstd "lib")
            (px-cargo-inputs 'oculante)))
    (home-page "https://github.com/woelper/oculante")
    (synopsis "Minimalistic image viewer with analysis and editing tools")
    (description
     "Oculante is a fast, minimalistic, cross-platform image viewer with
analysis and editing capabilities.  It supports numerous image formats
including common formats like PNG, JPEG, GIF, and specialized formats like
RAW, PSD, HDR, HEIC, and AVIF.  Features include GPU-accelerated rendering,
color analysis tools, basic editing operations, and support for animated
images.")
    (license license:expat)))

(define-public oculante-next
  ;; Development branch tracking the egui 0.36 / Rust 2024 rewrite.
  (let ((revision "0")
        (commit "b4ba8c18919a41ea90060d411461e970d527b77e"))
    (package
      (inherit oculante)
      (name "oculante-next")
      (version (git-version "1.0.0-rc.4" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/woelper/oculante")
               (commit commit)))
         (file-name (git-file-name name version))
         (sha256
          (base32 "0ygmqswcnh0gbra5a03fkmchhz6bb1pd73vnks580yhf2sbiy0p7"))))
      (arguments
       `(#:install-source? #f
         #:tests? #f
         #:rust ,rust-1.95
         #:cargo-build-flags '("--release" "--ignore-rust-version")
         #:phases
         (modify-phases %standard-phases
           (add-after 'configure 'patch-git-deps-to-path
             (lambda _
               (for-each
                (lambda (crate)
                  (let ((dir (car (find-files "guix-vendor"
                                              (string-append "^rust-" crate "-")
                                              #:directories? #t))))
                    (substitute* "Cargo.toml"
                      (((string-append "^" crate " = \\{ git = [^}]+\\}"))
                       (string-append crate " = { path = \"" dir "\" }")))))
                '("avif-parse"))))
           (add-before 'build 'set-cmake-policy
             (lambda _
               ;; Workaround for bundled glslang having old cmake_minimum_required
               (setenv "CMAKE_POLICY_VERSION_MINIMUM" "3.5")))
           ;; cargo install has no --ignore-rust-version.
           (replace 'install
             (lambda* (#:key outputs #:allow-other-keys)
               (install-file "target/release/oculante"
                             (string-append (assoc-ref outputs "out") "/bin"))))
           (add-after 'install 'wrap-program
             (lambda* (#:key inputs outputs #:allow-other-keys)
               (let ((out (assoc-ref outputs "out"))
                     (mesa (assoc-ref inputs "mesa"))
                     (vulkan (assoc-ref inputs "vulkan-loader"))
                     (wayland (assoc-ref inputs "wayland"))
                     (libxkbcommon (assoc-ref inputs "libxkbcommon")))
                 (wrap-program (string-append out "/bin/oculante")
                   `("LD_LIBRARY_PATH" ":" prefix
                     (,(string-append mesa "/lib")
                      ,(string-append vulkan "/lib")
                      ,(string-append wayland "/lib")
                      ,(string-append libxkbcommon "/lib"))))))))))
      (inputs
       (cons* alsa-lib
              expat
              fontconfig
              freetype
              gtk+
              libxcb
              libxkbcommon
              mesa
              vulkan-loader
              wayland
              `(,zstd "lib")
              (px-cargo-inputs 'oculante-next))))))

(define hayro-source
  ;; rnote depends on hayro via a pinned git revision; vendor it locally.
  (origin
    (method git-fetch)
    (uri (git-reference
          (url "https://github.com/LaurenzV/hayro")
          (commit "56c62b2a25232d5407af8efe819c49ad46605979")))
    (file-name "hayro-checkout")
    (sha256
     (base32 "0sv8q11538nsmsqy11xwp12vwqand17bibnka1f23msafl95b6sx"))))

(define-public rnote
  (package
    (name "rnote")
    (version "0.14.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/flxzt/rnote")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0bhsrxar06kg463py0qr8pr4dpcaqbwax4pmkgbvv5fnb5ryiqms"))
       (snippet
        #~(begin
            (use-modules (guix build utils))
            ;; Replace git dependencies with a local path and keep the vendored
            ;; hayro workspace separate from rnote's own workspace.
            (substitute* "Cargo.toml"
              (("hayro = \\{ git.*\\}")
               "hayro = { path = \"hayro/hayro\" }")
              (("hayro-svg = \\{ git.*\\}")
               "hayro-svg = { path = \"hayro/hayro-svg\" }")
              (("^resolver = \"2\"")
               "exclude = [\"hayro\"]\nresolver = \"2\""))))))
    (build-system cargo-build-system)
    (arguments
     `(#:install-source? #f
       #:tests? #f
       #:rust ,rust-1.92
       #:cargo-build-flags '("--release" "-p" "rnote")
       #:phases
       (modify-phases %standard-phases
         (add-after 'unpack 'unpack-hayro
           (lambda* (#:key native-inputs inputs #:allow-other-keys)
             (copy-recursively
              (assoc-ref (or native-inputs inputs) "hayro")
              "hayro")
             ;; Drop the test workspace member, which pulls an external git
             ;; dependency (sitro) that cannot be fetched offline.
             (substitute* "hayro/Cargo.toml"
               (("^[[:space:]]*\"hayro-tests\",?[[:space:]]*$") ""))))
         (add-after 'unpack-hayro 'generate-config
           (lambda* (#:key outputs #:allow-other-keys)
             (let ((out (assoc-ref outputs "out")))
               ;; Generate config.rs from template
               (substitute* "crates/rnote-ui/src/config.rs.in"
                 (("@APP_NAME@") "\"rnote\"")
                 (("@APP_NAME_CAPITALIZED@") "\"Rnote\"")
                 (("@APP_ID@") "\"com.github.flxzt.rnote\"")
                 (("@APP_IDPATH@") "\"/com/github/flxzt/rnote/\"")
                 (("@APP_VERSION@") "\"0.14.2\"")
                 (("@APP_VERSION_SUFFIX@") "\"\"")
                 (("@APP_AUTHOR_NAME@") "\"Felix Zwettler\"")
                 (("@APP_AUTHORS@") "\"Felix Zwettler\"")
                 (("@APP_WEBSITE@") "\"https://rnote.flxzt.net\"")
                 (("@APP_REPO_URL@") "\"https://github.com/flxzt/rnote\"")
                 (("@APP_ISSUES_URL@") "\"https://github.com/flxzt/rnote/issues\"")
                 (("@APP_SUPPORT_URL@")
                  "\"https://github.com/flxzt/rnote/discussions\"")
                 (("@APP_DONATE_URL@") "\"https://rnote.flxzt.net/donate/\"")
                 (("@PROFILE@") "\"default\"")
                 (("@GETTEXT_PACKAGE@") "\"rnote\"")
                 (("@LOCALEDIR@") (string-append "\"" out "/share/locale\""))
                 (("@DATADIR@") (string-append "\"" out "/share\""))
                 (("@LIBDIR@") (string-append "\"" out "/lib\"")))
               (copy-file "crates/rnote-ui/src/config.rs.in"
                          "crates/rnote-ui/src/config.rs")
               ;; Substitute meson template variables in data files
               (let ((app-id "com.github.flxzt.rnote"))
                 (substitute* "crates/rnote-ui/data/app.desktop.in.in"
                   (("@APP_ID@") app-id)
                   (("@APP_NAME@") "rnote")
                   (("@DESKTOP_FILE_NAME_ENTRY@") "Rnote"))
                 (substitute* "crates/rnote-ui/data/app.gschema.xml.in"
                   (("@APP_ID@") app-id)
                   (("@APP_IDPATH@") "/com/github/flxzt/rnote/"))
                 (substitute* "crates/rnote-ui/data/app.metainfo.xml.in.in"
                   (("@APP_ID@") app-id)
                   (("@APP_NAME_CAPITALIZED@") "Rnote"))
                 (substitute* "crates/rnote-ui/data/app.mimetype.xml.in"
                   (("@APP_NAME@") "rnote"))))))
         (replace 'install
           (lambda* (#:key outputs #:allow-other-keys)
             (let* ((out (assoc-ref outputs "out"))
                    (bin (string-append out "/bin"))
                    (share (string-append out "/share"))
                    (apps (string-append share "/applications"))
                    (icons-scalable (string-append share
                                     "/icons/hicolor/scalable/apps"))
                    (icons-symbolic (string-append share
                                     "/icons/hicolor/symbolic/apps"))
                    (icons-mime (string-append share
                                 "/icons/hicolor/scalable/mimetypes"))
                    (schemas (string-append share "/glib-2.0/schemas"))
                    (metainfo (string-append share "/metainfo"))
                    (mime (string-append share "/mime/packages")))
               ;; Install binary
               (mkdir-p bin)
               (install-file "target/release/rnote" bin)
               ;; Desktop file
               (mkdir-p apps)
               (install-file "crates/rnote-ui/data/app.desktop.in.in"
                             apps)
               (rename-file (string-append apps "/app.desktop.in.in")
                            (string-append apps
                                           "/com.github.flxzt.rnote.desktop"))
               ;; Icons
               (mkdir-p icons-scalable)
               (copy-file "crates/rnote-ui/data/icons/scalable/apps/rnote.svg"
                          (string-append icons-scalable
                                         "/com.github.flxzt.rnote.svg"))
               (mkdir-p icons-symbolic)
               (copy-file
                "crates/rnote-ui/data/icons/symbolic/apps/rnote-symbolic.svg"
                (string-append icons-symbolic
                               "/com.github.flxzt.rnote-symbolic.svg"))
               (mkdir-p icons-mime)
               (copy-file
                "crates/rnote-ui/data/icons/scalable/mimetypes/application-rnote.svg"
                (string-append icons-mime "/application-rnote.svg"))
               ;; GSchema
               (mkdir-p schemas)
               (install-file "crates/rnote-ui/data/app.gschema.xml.in"
                             schemas)
               (rename-file
                (string-append schemas "/app.gschema.xml.in")
                (string-append schemas
                               "/com.github.flxzt.rnote.gschema.xml"))
               ;; Metainfo
               (mkdir-p metainfo)
               (install-file "crates/rnote-ui/data/app.metainfo.xml.in.in"
                             metainfo)
               (rename-file
                (string-append metainfo "/app.metainfo.xml.in.in")
                (string-append metainfo
                               "/com.github.flxzt.rnote.metainfo.xml"))
               ;; MIME type
               (mkdir-p mime)
               (install-file "crates/rnote-ui/data/app.mimetype.xml.in"
                             mime)
               (rename-file
                (string-append mime "/app.mimetype.xml.in")
                (string-append mime "/com.github.flxzt.rnote.xml")))))
         (add-after 'install 'compile-gschemas
           (lambda* (#:key outputs #:allow-other-keys)
             (let ((schemas (string-append (assoc-ref outputs "out")
                                           "/share/glib-2.0/schemas")))
               (invoke "glib-compile-schemas" schemas))))
         (add-after 'install 'wrap-program
           (lambda* (#:key inputs outputs #:allow-other-keys)
             (let ((out (assoc-ref outputs "out")))
               ;; Wrap for GSettings schemas
               (wrap-program (string-append out "/bin/rnote")
                 `("XDG_DATA_DIRS" ":" prefix
                   (,(string-append out "/share"))))))))))
    (native-inputs
     `(("glib:bin" ,glib "bin")
       ("hayro" ,hayro-source)
       ("pkg-config" ,pkg-config)))
    (inputs
     (cons* alsa-lib
            cairo
            gettext-minimal
            gtk
            libadwaita
            poppler
            (px-cargo-inputs 'rnote)))
    (home-page "https://github.com/flxzt/rnote")
    (synopsis "Vector-based drawing app for handwritten notes and sketches")
    (description
     "Rnote is an open-source vector-based drawing application for sketching,
handwritten notes, and annotating documents and pictures.  It features an
adaptive UI powered by libadwaita, an infinite canvas, pressure-sensitive
input with pen/stylus support, various document export options (SVG, PDF, PNG,
JPEG), and import of PDF, bitmap images, and Xournal++ files.")
    (license license:gpl3+)))

(define-public curtail
  (package
    (name "curtail")
    (version "1.17.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Huluti/Curtail")
             (commit version)))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0nnmk2iddmsrz2dj2qhljpiq9fmb2xv6hznsdcmpalbc5f1jnf3q"))))
    (build-system meson-build-system)
    (arguments
     (list
      #:glib-or-gtk? #t
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'skip-update-checks
            (lambda _
              ;; Don't run gtk-update-icon-cache or update-desktop-database
              ;; at install time -- the build user can't write to the cache.
              (substitute* "meson.build"
                (("gtk_update_icon_cache: true")
                 "gtk_update_icon_cache: false")
                (("update_desktop_database: true")
                 "update_desktop_database: false"))))
          (add-after 'glib-or-gtk-wrap 'python-and-gi-wrap
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let ((bin (string-append #$output "/bin/curtail"))
                    (compressors
                     (map (lambda (file)
                            (dirname (search-input-file inputs file)))
                          '("/bin/jpegoptim"
                            "/bin/pngquant"
                            "/bin/cwebp"
                            "/bin/scour"))))
                (wrap-program bin
                  `("GUIX_PYTHONPATH" ":" prefix
                    (,(getenv "GUIX_PYTHONPATH")))
                  `("GI_TYPELIB_PATH" ":" prefix
                    (,(getenv "GI_TYPELIB_PATH")))
                  `("PATH" ":" prefix ,compressors))))))))
    (native-inputs
     (list `(,glib "bin")
           blueprint-compiler
           desktop-file-utils
           gettext-minimal
           gobject-introspection
           `(,gtk "bin")
           pkg-config))
    (inputs
     (list bash-minimal
           gtk
           jpegoptim
           libadwaita
           libwebp
           pngquant
           python
           python-pygobject
           python-scour))
    (home-page "https://github.com/Huluti/Curtail")
    (synopsis "Image compression tool for GNOME")
    (description
     "Curtail is a useful image compressor for GNOME, supporting PNG, JPEG,
WebP and SVG file types.  Both lossy and lossless compression are available,
and metadata can be preserved.")
    (license license:gpl3+)))

(define-public vitrine
  (package
    (name "vitrine")
    (version "0.1.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/franzos/vitrine")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1g2z9hq183ymkqnr61s17cnax9a7cqsii2vnsdqpp9nxbdvrpb7j"))))
    (build-system cargo-build-system)
    (arguments
     (list
      #:install-source? #f
      #:rust rust-1.95
      #:cargo-test-flags
      ;; These write /bin/sh scripts, which the build environment lacks.
      ''("--"
         "--skip=index::tests::cancel_stops_a_running_tool_call"
         "--skip=delete::tests::partial_delete_splits_and_reports_stderr"
         "--skip=delete::tests::command_runs_once_per_chunk"
         "--skip=gui::app::tests::gui_delete_from_the_viewer_moves_on"
         "--skip=gui::app::tests::gui_delete_asks_first_and_marks_gone_files_missing"
         "--skip=gui::app::tests::gui_rescan_and_hide_wait_for_a_running_delete")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'wrap-program
            (lambda* (#:key inputs #:allow-other-keys)
              ;; eframe dlopens GL, Wayland and X11.
              (wrap-program (string-append #$output "/bin/vitrine")
                `("LD_LIBRARY_PATH" ":" prefix
                  ,(map (lambda (lib)
                          (dirname (search-input-file inputs
                                                      (string-append "lib/" lib))))
                        '("libEGL.so" "libwayland-client.so" "libxkbcommon.so"
                          "libX11.so" "libXcursor.so" "libXi.so" "libXrandr.so")))
                `("PATH" ":" suffix
                  (,(dirname (search-input-file inputs "bin/ffmpeg")))))))
          (add-after 'install 'install-desktop-entry
            (lambda _
              (let ((share (string-append #$output "/share")))
                (install-file "assets/com.gofranz.vitrine.desktop"
                              (string-append share "/applications"))
                (install-file "assets/com.gofranz.vitrine.svg"
                              (string-append share "/icons/hicolor/scalable/apps"))
                (install-file "assets/com.gofranz.vitrine.png"
                              (string-append share "/icons/hicolor/256x256/apps"))))))))
    (native-inputs (list pkg-config))
    (inputs
     (cons* ffmpeg
            libheif
            libjpeg-turbo-3
            libx11
            libxcursor
            libxi
            libxkbcommon
            libxrandr
            mesa
            sqlite-next
            wayland
            (px-cargo-inputs 'vitrine)))
    (home-page "https://github.com/franzos/vitrine")
    (synopsis "Image catalog and viewer with face recognition")
    (description
     "Vitrine is a local viewer for a dated photo folder tree.  It indexes
images and videos, offers place filters and a world map, and can optionally
group photos by face.  It never modifies image files, and deletes them only
when asked.")
    (license license:gpl3)))
