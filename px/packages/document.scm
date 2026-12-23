;;; Package Repository for GNU Guix
;;; Copyright © 2021-2024 Hamzeh Nasajpour <h.nasajpour@pantherx.org>
;;; Copyright © 2021-2025 Franz Geffke <mail@gofranz.com>

(define-module (px packages document)
  #:use-module (guix download)
  #:use-module (guix git-download)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix utils)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (px self)
  #:use-module (guix build-system qt)
  #:use-module (gnu packages aspell)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages hunspell)
  #:use-module (gnu packages libreoffice)
  #:use-module (gnu packages base)
  #:use-module (gnu packages perl)
  #:use-module (gnu packages python)
  #:use-module (gnu packages sqlite)
  #:use-module (gnu packages textutils)
  #:use-module (px packages rust-crates))

(define-public featherpad
  (package
    (inherit (@ (gnu packages text-editors) featherpad))
    (version "1.6.4")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/tsujan/FeatherPad")
             (commit (string-append "V" version))))
       (file-name (git-file-name "featherpad" version))
       (sha256
        (base32 "138930wx4ah1w2va7cbhywwwi46yp8kd0zhgl4arym5icdb69xh4"))))))

(define-public papers
  (let ((base (@ (gnu packages gnome) papers)))
    (package
      (inherit base)
      (version "51.1")
      (source
       (origin
         (method url-fetch)
         (uri (string-append "mirror://gnome/sources/papers/"
                             (version-major version) "/papers-" version
                             ".tar.xz"))
         (sha256
          (base32 "0svrwikg15k0j8h1286zcik72sda2bf005yspfn2lg9vi0lv43dc"))))
      (arguments
       (substitute-keyword-arguments (package-arguments base)
         ((#:configure-flags flags)
          #~(cons* "-Dnautilus=false" "-Ddocumentation=false" #$flags))))
      ;; Upstream's crates belong to its own version; swap in ours.
      (inputs
       (append (remove (match-lambda
                         ((_ (? origin?)) #t)
                         ((label _ ...) (string=? label "nautilus")))
                       (package-inputs base))
               (map (lambda (crate) (list "crate" crate))
                    (px-cargo-inputs 'papers)))))))

;; SCOWL now builds its word lists from an SQLite database, generated at build
;; time by combine.py, before speller/ derives the Hunspell dictionaries.
(define (scowl-hunspell-dictionary base)
  (package
    (inherit base)
    (version "2026.02.25")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/en-wl/wordlist")
             (commit (string-append "rel-" version))))
       (file-name (git-file-name "scowl" version))
       (sha256
        (base32 "1wgrvjvg8n181cv49asmwma826gi7j7m36j44psbdszifya3fd30"))))
    (native-inputs (list aspell dos2unix hunspell perl python sqlite zip))
    (arguments
     (substitute-keyword-arguments (package-arguments base)
       ((#:phases phases)
        `(modify-phases ,phases
           (replace 'make-reproducible
             (lambda _
               (substitute* '("speller/HEADER.sh" "speller/README_en.txt.sh")
                 (("`date`") ""))))
           (replace 'build
             (lambda _
               (invoke "make" "SHELL=bash")
               (invoke "make" "-C" "speller" "SHELL=bash" "hunspell")))))))
    (home-page "http://wordlist.aspell.net/")))

(define-public hunspell-dict-en
  (scowl-hunspell-dictionary (@ (gnu packages hunspell) hunspell-dict-en)))

(define-public hunspell-dict-en-us
  (scowl-hunspell-dictionary (@ (gnu packages hunspell) hunspell-dict-en-us)))
