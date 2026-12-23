;;; Package Repository for GNU Guix
;;; Copyright © 2021-2023 Reza Alizadeh Majd <r.majd@pantherx.org>
;;; Copyright © 2021-2025 Franz Geffke <mail@gofranz.com>

(define-module (px packages common)
  #:use-module ((guix licenses)
                #:prefix license:)
  #:use-module (guix download)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (guix build-system gnu)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system python)
  #:use-module (gnu packages cmake)
  #:use-module (gnu packages haskell-xyz)
  #:use-module (gnu packages libffi)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-check)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages serialization)
  #:use-module (gnu packages sphinx)
  #:use-module (guix utils)
  #:use-module (gnu packages autotools)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages curl)
  #:use-module (gnu packages check)
  #:use-module (gnu packages networking)
  #:use-module (gnu packages tls)
  #:use-module (px packages python-xyz))

(define-public capnproto-shared
  (package
    (inherit capnproto)
    (name "capnproto-shared")
    (arguments
     `(#:configure-flags '("-DBUILD_SHARED_LIBS=ON")
       ,@(package-arguments capnproto)))))

(define-public python-pycapnp
  (package
    (inherit (@ (gnu packages python-xyz) python-pycapnp))
    (version "2.3.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/capnproto/pycapnp")
             (commit (string-append "v" version))))
       (file-name (git-file-name "python-pycapnp" version))
       (sha256
        (base32 "19kw3n6szcd3a0mxj1dz4m07fvy2rgbbgf0fqhca8hz22cnzifhy"))))))

(define-public cpr
  (package
    (name "cpr")
    (version "1.15.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://github.com/libcpr/cpr/archive/" version
                           ".tar.gz"))
       (sha256
        (base32 "05i74b4vpjag3navylmbyj5r6zr9662hds0p6my5vjn462h65z62"))))
    (arguments
     `(#:tests? #f
       #:configure-flags '("-DCPR_USE_SYSTEM_CURL=ON" "-DCPR_BUILD_TESTS=OFF")))
    (build-system cmake-build-system)
    (native-inputs `(("pkg-config" ,pkg-config)))
    (inputs `(("curl" ,curl)
              ("openssl" ,openssl)))
    (home-page "https://docs.libcpr.org/")
    (synopsis "C++ Requests: Curl for People ")
    (description "C++ Requests is a simple wrapper around libcurl
  inspired by the excellent Python Requests project.")
    (license license:expat)))

(define-public restclient-cpp
  (package
    (name "restclient-cpp")
    (version "0.5.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://github.com/mrtazz/restclient-cpp/archive/"
             version ".tar.gz"))
       (sha256
        (base32 "1wnn954rfc1870rv9sybfsvrgvrfhqi6ys1ls8s44wmrv4ahwifa"))))
    (arguments
     `(#:tests? #f))
    (build-system cmake-build-system)
    (native-inputs `(("libtool" ,libtool)
                     ("pkg-config" ,pkg-config)))
    (inputs `(("curl" ,curl)))
    (home-page "https://github.com/mrtazz/restclient-cpp")
    (synopsis "C++ client")
    (description "C++ client for making HTTP/REST requests ")
    (license license:expat)))

