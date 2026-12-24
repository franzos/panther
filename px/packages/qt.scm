;;; Package Repository for GNU Guix
;;; Copyright © 2021-2025 Franz Geffke <mail@gofranz.com>

(define-module (px packages qt)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix download)
  #:use-module (gnu packages documentation)
  #:use-module (guix packages)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system gnu)
  #:use-module (guix build-system qt)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages qt)
  #:use-module (gnu packages build-tools)
  #:use-module (srfi srfi-1)
  #:use-module (px packages desktop-tools))

(define-public qt-location-plugin-googlemap
  (package
    (name "qt-location-plugin-googlemap")
    (version "0.0.0.2")
    (source
     (origin
       (method url-fetch)
        (uri (string-append
                 "https://github.com/vladest/googlemaps/archive/refs/tags/v." version ".tar.gz"))
        (sha256
         (base32 "1w2vgall1alc2mw5vd4c0wfxa75vri4q1qqwhvrdyxbyj6azkhma"))))
    (arguments
     `(#:tests? #f ; no tests
       #:phases
       (modify-phases %standard-phases
         (replace 'configure
           (lambda* (#:key outputs #:allow-other-keys)
             (substitute* "googlemaps.pro"
               (("\\$\\$\\[QT_INSTALL_PLUGINS\\]")
                (string-append (assoc-ref outputs "out") "/lib/qt5/plugins")))
             (invoke "qmake" "googlemaps.pro" ))))))
    ;; gnu-build-system, not qt-build-system: the latter extends
    ;; cmake-build-system, so its build phase runs `cmake --build .` against a
    ;; tree qmake configured, which fails with "could not load cache". This is
    ;; how Guix packages every other qmake project.
    (build-system gnu-build-system)
    (inputs
     (list qtbase-5
           qtlocation-5
           qtdeclarative-5))
    (native-inputs
      (list pkg-config qttools-5))
    (home-page "https://github.com/vladest/googlemaps")
    (synopsis "Google Maps plugin for QtLocation")
    (description "GoogleMaps plugin for QtLocation module")
    (license license:gpl3+)))

(define-public qtutilities
  (package
    (name "qtutilities")
    (version "6.24.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/Martchus/qtutilities/archive/refs/tags/v"
             version ".tar.gz"))
       (sha256
        (base32 "0iarxp8aykvbl6ykv7mnp1di2631vrwm39pq87hfqzg7axhvan6m"))))
    (build-system cmake-build-system)
    (native-inputs (list cpputilities qtbase qttools))
    (arguments
     `(#:tests? #f
       #:configure-flags '("-DQT_PACKAGE_PREFIX=Qt6")))
    (home-page "https://github.com/Martchus/qtutilities")
    (synopsis "Common Qt related C++ classes and routines")
    (description "Common Qt related C++ classes and routines")
    (license license:gpl2+)))