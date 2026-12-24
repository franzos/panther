;;; Package Repository for GNU Guix
;;; Copyright © 2021-2026 Franz Geffke <mail@gofranz.com>

(define-module (px system common)
  #:use-module (gnu packages package-management)
  #:use-module (gnu services base)
  #:use-module (guix build-system)
  #:use-module (guix build-system channel)
  #:use-module (guix build-system trivial)
  #:use-module (guix channels)
  #:use-module ((guix config) #:select (%system))
  #:use-module (guix describe)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix store)
  #:use-module (ice-9 match)

  #:export (%gofranz-substitute-server-url
            %nonguix-substitute-server-url
            %nonguix-mirror-substitute-server-url
            %gofranz-substitute-server-key
            %nonguix-substitute-server-key
            %all-substitute-server-urls
            %all-substitute-server-keys
            %pantherx-default-channels
            pantherx-guix
            pantherx-guix-configuration))

(define %gofranz-substitute-server-url
  "https://substitutes.guix.gofranz.com")

;; Official nonguix substitutes - re-enabled 2026-07-04 (availability
;; restored).
;; See https://ultrarare.space/en/posts/guix-build-farm/
(define %nonguix-substitute-server-url
  "https://substitutes.nonguix.org")

;; Transparent mirror of nonguix substitutes operated by guix.moe.  Retains the
;; original nonguix signing key, so %nonguix-substitute-server-key is reused
;; below.  Marked as a testing endpoint upstream (added 2026-04-03).  Dropped
;; from %all-substitute-server-urls 2026-07-07 now that the official nonguix
;; server is back; definition kept for quick fallback.
(define %nonguix-mirror-substitute-server-url
  "https://cache-test.guix.moe")

(define %gofranz-substitute-server-key
  (plain-file "substitutes.guix.gofranz.com.pub"
   "(public-key
 (ecc
  (curve Ed25519)
  (q #0096373009D945F86C75DFE96FC2D21E2F82BA8264CB69180AA4F9D3C45BAA47#)
  )
 )
"))

(define %nonguix-substitute-server-key
  (plain-file "substitutes.nonguix.org.pub"
   "(public-key
 (ecc
  (curve Ed25519)
  (q #C1FD53E5D4CE971933EC50C9F307AE2171A2D3B52C804642A7A35F84F3A4EA98#)
  )
 )
"))

;; Aggregates of every server above, in preference order.  Use these to enable
;; all substitute servers at once instead of listing each one individually.
(define %all-substitute-server-urls
  (list %gofranz-substitute-server-url
        %nonguix-substitute-server-url
        ;; %nonguix-mirror-substitute-server-url  ; disabled: official nonguix live again
        ))

(define %all-substitute-server-keys
  (list %gofranz-substitute-server-key
        %nonguix-substitute-server-key))

(define %pantherx-default-channels
  (append (list (channel
                  (name 'pantherx)
                  (branch "master")
                  (url "https://codeberg.org/gofranz/panther.git")
                  (introduction
                   (make-channel-introduction
                    "54b4056ac571611892c743b65f4c47dc298c49da"
                    (openpgp-fingerprint
                     "A36A D41E ECC7 A871 1003  5D24 524F EB1A 9D33 C9CB")))))
          %default-channels))

;; Reusing the running guix's profile skips the channel checkout and the Guix
;; derivation computation on every reconfigure. The profile only fits its own
;; architecture, so any other system is built from the channels.
(define (profile-build-system profile)
  (build-system
    (name 'profile)
    (description "Reuse a guix profile, or build from channels.")
    (lower (lambda* (name #:key system target #:allow-other-keys #:rest args)
             (if (string=? system %system)
                 ((build-system-lower trivial-build-system)
                  name #:system system #:target target
                  #:inputs '() #:native-inputs '() #:outputs '("out")
                  #:builder #~(symlink #$profile #$output))
                 (apply (build-system-lower channel-build-system)
                        name args))))))

;; Falls back to building from the channels when there is no profile (e.g.
;; running from a source checkout).
(define (pantherx-guix)
  (let ((from-channels (guix-for-channels
                        (match (current-channels)
                          (() %pantherx-default-channels)
                          (channels channels)))))
    (match (and=> (current-profile) canonicalize-path)
      ((and (? string?) (? direct-store-path?) profile)
       (package
         (inherit from-channels)
         (build-system (profile-build-system profile))))
      (_ from-channels))))

(define (pantherx-guix-configuration config)
  "Return CONFIG, a <guix-configuration>, set up for the PantherX channels and
substitute servers."
  (guix-configuration
    (inherit config)
    (guix (pantherx-guix))
    (authorized-keys
     (append %all-substitute-server-keys
             %default-authorized-guix-keys))
    (substitute-urls
     (append %all-substitute-server-urls
             %default-substitute-urls))
    (channels %pantherx-default-channels)))
