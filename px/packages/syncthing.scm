;;; Package Repository for GNU Guix
;;; Copyright © 2026 Franz Geffke <mail@gofranz.com>

(define-module (px packages syncthing)
  #:use-module (guix download)
  #:use-module (guix packages))

(define-public syncthing
  (package
    (inherit (@ (gnu packages syncthing) syncthing))
    (version "2.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://github.com/syncthing/syncthing"
                           "/releases/download/v" version
                           "/syncthing-source-v" version ".tar.gz"))
       (sha256
        (base32 "0h2m7fcvnyzfa39pjw88ik37j0wxrd442kr8bx493r4kn9yd3iaj"))))))
