;;; Package Repository for GNU Guix
;;; Copyright © 2026 Franz Geffke <mail@gofranz.com>

(define-module (px services audio)
  #:use-module (gnu services dbus)
  #:export (rtkit-daemon-service-type))

;; Deprecated: use rtkit-service-type from (gnu services dbus).
(define rtkit-daemon-service-type
  rtkit-service-type)
