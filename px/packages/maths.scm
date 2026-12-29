;;; Package Repository for GNU Guix
;;; Copyright © 2026 Franz Geffke <mail@gofranz.com>

(define-module (px packages maths)
  #:use-module ((guix licenses)
                #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix git-download)
  #:use-module (guix gexp)
  #:use-module (guix utils)
  #:use-module (gnu packages algebra)
  #:use-module (gnu packages maths))

(define-public libqalculate
  (package
    (inherit (@ (gnu packages maths) libqalculate))
    (version "5.13.2")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Qalculate/libqalculate/")
             (commit (string-append "v" version))))
       (file-name (git-file-name "libqalculate" version))
       (sha256
        (base32 "1sqmkb15wgfnhx80ja7lxy1rn21jyp2gl0sg33dnlnx3scv60vh9"))))))

(define-public qalculate-gtk
  (package
    (inherit (@ (gnu packages maths) qalculate-gtk))
    (version "5.13.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Qalculate/qalculate-gtk/")
             (commit (string-append "v" version))))
       (file-name (git-file-name "qalculate-gtk" version))
       (sha256
        (base32 "09w2r35bx0nj4fk97xpbnsy917l2ns5fabjqagpqwj180dq6qhhn"))))
    (inputs
     (modify-inputs (package-inputs (@ (gnu packages maths) qalculate-gtk))
       (replace "libqalculate" libqalculate)))))

(define-public eigen-next
  (package
    (inherit eigen)
    (version "5.0.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://gitlab.com/libeigen/eigen.git")
             (commit version)))
       (file-name (git-file-name "eigen" version))
       (sha256
        (base32 "1aksb7jmxxhp45q8aa3z483cvz3nl52nsn7fka4hbnpd8lqvadgi"))))
    (arguments
     (list #:tests? #f                  ;header-only
           #:configure-flags
           #~(list "-DEIGEN_BUILD_BLAS=OFF"
                   "-DEIGEN_BUILD_LAPACK=OFF"
                   "-DEIGEN_BUILD_TESTING=OFF")))
    (properties '((hidden? . #t)))))

(define-public ceres-next
  (package
    (inherit ceres)
    (version "2.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ceres-solver/ceres-solver")
             (commit version)))
       (file-name (git-file-name "ceres-solver" version))
       (sha256
        (base32 "1y9pl3iwkrwg2sf4as1vb49416gh0c43kcjb441mjkihr1flf9z5"))))
    (arguments
     (substitute-keyword-arguments (package-arguments ceres)
       ((#:phases phases)
        #~(modify-phases #$phases
            (add-after 'unpack 'accept-eigen-5
              (lambda _
                (substitute* "CMakeLists.txt"
                  (("find_package\\(Eigen3 3\\.3 REQUIRED\\)")
                   "find_package(Eigen3 REQUIRED)"))))))))
    (propagated-inputs
     (modify-inputs (package-propagated-inputs ceres)
       (replace "eigen" eigen-next)))
    ;; Without suitesparse and openblas, which dependents would also need.
    (inputs '())
    (properties
     `((hidden? . #t)
       ,@(package-properties ceres)))))
