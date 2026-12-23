;;; Package Repository for GNU Guix
;;; Copyright © 2021-2025 Franz Geffke <mail@gofranz.com>
;;; Copyright © 2023, 2025 Giacomo Leidi <therewasa@fishinthecalculator.me>

(define-module (px services networking)
  #:use-module (gnu)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages base)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages screen)
  #:use-module (gnu services admin)
  #:use-module (gnu services configuration)
  #:use-module (gnu services shepherd)
  #:use-module (gnu system)
  #:use-module (gnu system shadow)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix records)
  #:use-module (ice-9 match)
  #:use-module (ice-9 pretty-print)
  #:use-module (px packages networking)
  #:use-module (srfi srfi-1)

  #:export (nebula-configuration
            nebula-configuration-package
            nebula-configuration-provision
            nebula-configuration-config-path
            %default-nebula-configuration
            nebula-service-type
            tailscale-configuration
            tailscale-service-type

            mullvad-daemon-service-type
            mullvad-daemon-shepherd-services
            mullvad-daemon-user
            mullvad-daemon-group
            mullvad-daemon-configuration
            mullvad-daemon-configuration?
            mullvad-daemon-configuration-fields
            mullvad-daemon-configuration-mullvad-vpn-desktop
            mullvad-daemon-configuration-user
            mullvad-daemon-configuration-group
            mullvad-daemon-configuration-supplementary-groups
            mullvad-daemon-configuration-cachedir
            mullvad-daemon-configuration-configdir
            mullvad-daemon-configuration-datadir
            mullvad-daemon-configuration-logdir

            vpnmux-configuration
            vpnmux-configuration?
            vpnmux-configuration-vpnmux
            vpnmux-configuration-nftables
            vpnmux-configuration-mullvad
            vpnmux-configuration-tailscale
            vpnmux-configuration-log-level
            vpnmux-configuration-group
            vpnmux-shepherd-service
            vpnmux-service-type

            dnclient-configuration
            dnclient-configuration?
            dnclient-configuration-dnclient
            dnclient-configuration-state-dir
            dnclient-configuration-log-file
            dnclient-configuration-server
            dnclient-configuration-name
            dnclient-shepherd-service
            dnclient-service-type

            network-manager-dispatcher-service-type))

;;
;; Nebula SERVICE
;;

(define-record-type* <nebula-configuration> nebula-configuration
                     make-nebula-configuration
  nebula-configuration?
  (package
    nebula-configuration-package
    (default nebula))
  (provision nebula-configuration-provision)
  (config-path nebula-configuration-config-path))

(define nebula-profile-packages
  (lambda (configurations)
    (fold (lambda (config prv)
            (let ((pkg (nebula-configuration-package config)))
              (if (memq pkg prv) prv
                  (cons pkg prv))))
          '() configurations)))

(define (nebula-shepherd-service config)
  (match config
    (($ <nebula-configuration> package provision config-path)
     (let ((log-path (string-append "/var/log/"
                                    (symbol->string (car provision)) ".log")))
       (shepherd-service (provision provision)
                         (documentation
                          "Run configured instance of nebula on system start")
                         (requirement '(networking user-processes))
                         (start #~(make-forkexec-constructor (list (string-append #$package
                                                                    "/bin/nebula")
                                                                   "-config"
                                                                   #$config-path)
                                                             #:log-file #$log-path
                                                             #:environment-variables
                                                             (cons*
                                                              "HOME=/root"
                                                              "XDG_DATA_HOME=/root/.local/share"
                                                              "XDG_CONFIG_HOME=/root/.config"
                                                              "SSL_CERT_DIR=/run/current-system/profile/etc/ssl/certs"
                                                              "SSL_CERT_FILE=/run/current-system/profile/etc/ssl/certs/ca-certificates.crt"
                                                              (default-environment-variables))))
                         (stop #~(make-kill-destructor)))))))

(define (nebula-shepherd-services configurations)
  (map nebula-shepherd-service configurations))

(define %default-nebula-configuration
  (nebula-configuration (provision '(nebula))
                        (config-path "/etc/nebula/config.yml")))

(define %nebula-log-rotations
  (list "/var/log/nebula.log"))

(define nebula-service-type
  (service-type (name 'nebula)
                (extensions (list (service-extension
                                   shepherd-root-service-type
                                   nebula-shepherd-services)
                                  (service-extension profile-service-type
                                                     nebula-profile-packages)
                                  (service-extension log-rotation-service-type
                                                     (const
                                                      %nebula-log-rotations))))
                (default-value (list %default-nebula-configuration))
                (description
                 "Run configured instance of nebula on system start")))

;;
;; Tailscale SERVICE
;;

(define-public (tailscale-configuration) '())

(define (tailscale-shepherd-service config)
  (list (shepherd-service
         (documentation "Run the tailscale daemon")
         (provision '(tailscaled tailscale))
         (requirement '(user-processes))
         (start
          #~(lambda _
              (fork+exec-command (list #$(file-append tailscaled "/bin/tailscaled")))))
         (stop #~(make-kill-destructor)))))

(define-public tailscale-service-type
  (service-type
   (name 'tailscale)
   (extensions
    (list (service-extension shepherd-root-service-type tailscale-shepherd-service)))
   (default-value (tailscale-configuration))
   (description "Run and connect to tailscale")))

;;
;; Mullvad VPN daemon
;;

(define %default-mullvad-daemon-supplementary-groups
  '("netdev" "users"))

(define-maybe/no-serialization string)

(define-configuration/no-serialization mullvad-daemon-configuration
  (mullvad-vpn-desktop
   (package mullvad-vpn-desktop)
   "The mullvad-vpn-desktop package that will be installed in the system profile.")
  (user
   (maybe-string)
   "The user that will be used to run @command{mullvad-daemon}.  When unset the
root user will be used.")
  (group
   (maybe-string)
   "The group that will be used to run @command{mullvad-daemon}.  When unset the
root group will be used.")
  (supplementary-groups
   (list-of-strings '())
   "A list of supplementary groups that will be created and to which the
configured @code{user} will be added.  The @code{netdev} and @code{users}
are always appended to this fields value.  This field is ignored when the
user is root.")
  (management-socket-group
   (maybe-string)
   "Group allowed to use the management socket, passed to the daemon as
@env{MULLVAD_MANAGEMENT_SOCKET_GROUP}.  The group is created as a system
group.  When unset the socket is world-accessible.")
  (configdir
   (string "/etc/mullvad-vpn")
   "The directory where mullvad-daemon will write its configs.")
  (cachedir
   (string "/var/cache/mullvad-vpn")
   "The directory where mullvad-daemon will write cache data.")
  (datadir
   (string "/var/lib/mullvad-vpn")
   "Created for compatibility; mullvad-daemon has no setting for it.")
  (logdir
   (string "/var/log/mullvad-vpn")
   "The directory where mullvad-daemon will write logs."))

(define (mullvad-daemon-user config)
  (define user (mullvad-daemon-configuration-user config))
  (if (maybe-value-set? user)
      user
      "root"))

(define (mullvad-daemon-group config)
  (define user (mullvad-daemon-configuration-user config))
  (define group (mullvad-daemon-configuration-group config))
  (if (and (maybe-value-set? user)
           (maybe-value-set? group))
      group
      "root"))

(define (mullvad-daemon-socket-group config)
  (let ((group (mullvad-daemon-configuration-management-socket-group config)))
    (and (maybe-value-set? group) group)))

(define (mullvad-daemon-accounts config)
  (let ((user (mullvad-daemon-user config))
        (group (mullvad-daemon-group config))
        (socket-group (mullvad-daemon-socket-group config))
        (supplementary-groups
         (mullvad-daemon-configuration-supplementary-groups config)))
    (append
     (if socket-group
         (list (user-group (name socket-group) (system? #t)))
         '())
     (if (string=? user "root")
        '()
        (append
         (map (lambda (name)
                (user-group (name name) (system? #t)))
              supplementary-groups)
         (list (user-group (name group) (system? #t))
               (user-account
                (name user)
                (group group)
                (system? #t)
                (comment "Mullvad's daemon user account")
                (home-directory "/var/empty")
                (shell "/run/current-system/profile/sbin/nologin")
                (supplementary-groups
                 (append supplementary-groups
                         %default-mullvad-daemon-supplementary-groups)))))))))

(define (mullvad-daemon-activation config)
  (let ((user (mullvad-daemon-user config))
        (configdir (mullvad-daemon-configuration-configdir config))
        (cachedir (mullvad-daemon-configuration-cachedir config))
        (datadir (mullvad-daemon-configuration-datadir config))
        (logdir (mullvad-daemon-configuration-logdir config)))
    #~(begin
        (use-modules (guix build utils))
        (let* ((user (getpwnam #$user))
               (uid (passwd:uid user))
               (gid (passwd:gid user))
               (dirs (list #$configdir #$cachedir #$datadir #$logdir)))
          (for-each (lambda (dir)
                      (mkdir-p dir)
                      (chown dir uid gid))
                    dirs)))))

(define (mullvad-daemon-shepherd-services config)
  (let* ((user (mullvad-daemon-user config))
         (group (mullvad-daemon-group config))
         (package
          (mullvad-daemon-configuration-mullvad-vpn-desktop config))
         (command (file-append package "/bin/mullvad-daemon"))
         (socket-group (mullvad-daemon-socket-group config))
         (environment
          (append
           (list (string-append "MULLVAD_SETTINGS_DIR="
                                (mullvad-daemon-configuration-configdir config))
                 (string-append "MULLVAD_CACHE_DIR="
                                (mullvad-daemon-configuration-cachedir config))
                 (string-append "MULLVAD_LOG_DIR="
                                (mullvad-daemon-configuration-logdir config)))
           (if socket-group
               (list (string-append "MULLVAD_MANAGEMENT_SOCKET_GROUP="
                                    socket-group))
               '()))))
    (list
     (shepherd-service (provision '(mullvad-early-boot-blocking))
                       (respawn? #f)
                       (documentation "Mullvad early boot network blocker")
                       (start
                        #~(lambda _
                            (zero? (spawn-command
                                    (list #$command "--initialize-early-boot-firewall")
                                    #:user #$user
                                    #:group #$group)))))
     (shepherd-service (provision '(mullvad-daemon))
                       (requirement '(mullvad-early-boot-blocking
                                      networking))
                       (respawn? #t)
                       (documentation "Mullvad VPN daemon")
                       (start
                        #~(make-forkexec-constructor
                           (list #$command "-v" "--disable-stdout-timestamps")
                           #:user #$user
                           #:group #$group
                           #:environment-variables
                           (append '#$environment
                                   (default-environment-variables))))
                       (stop
                        #~(make-kill-destructor))))))

(define mullvad-daemon-service-type
  (service-type (name 'mullvad-daemon)
                (extensions
                 (list (service-extension profile-service-type
                                          (lambda (config)
                                            (list
                                             (mullvad-daemon-configuration-mullvad-vpn-desktop config))))
                       (service-extension account-service-type
                                          mullvad-daemon-accounts)
                       (service-extension activation-service-type
                                          mullvad-daemon-activation)
                       (service-extension shepherd-root-service-type
                                          mullvad-daemon-shepherd-services)))
                (default-value (mullvad-daemon-configuration))
                (description
                 "This service provides a way to run Mullvad's daemon as Shepherd services.")))

;;
;; vpnmux SERVICE
;;

(define-configuration/no-serialization vpnmux-configuration
  (vpnmux
   (package vpnmux)
   "The @code{vpnmux} package to run.")
  (nftables
   (package nftables)
   "The package providing the @command{nft} binary used to manage firewall
rules (exported as @env{VPNMUX_NFT}).")
  (mullvad
   (package mullvad-vpn-desktop)
   "The package providing the @command{mullvad} CLI the daemon drives
(exported as @env{VPNMUX_MULLVAD}).")
  (tailscale
   (package tailscale)
   "The package providing the @command{tailscale} CLI the daemon drives
(exported as @env{VPNMUX_TAILSCALE}).")
  (log-level
   (maybe-string)
   "When set, exported as @env{VPNMUX_LOG} to raise the daemon's log
verbosity, e.g. @code{\"debug\"}.")
  (group
   (string "vpnmux")
   "System group whose members may drive @command{vpnmux set}/@command{status}
without @command{sudo}.  When non-empty, the activation creates the group and
chowns @file{/var/lib/vpnmux} and @file{/run/vpnmux} to @code{root:<group>}
with mode @code{02770} (setgid, group rwx).  Set to the empty string to keep
the dirs root-only (CLI then requires @command{sudo}).  Mirrors
@env{MULLVAD_MANAGEMENT_SOCKET_GROUP}."))

(define (vpnmux-accounts config)
  ;; Create the CLI group as a system group when configured; the daemon itself
  ;; runs as root, so no user account is needed.
  (let ((group (vpnmux-configuration-group config)))
    (if (string-null? group)
        '()
        (list (user-group (name group) (system? #t))))))

(define (vpnmux-activation config)
  ;; /var/lib/vpnmux holds the desired state, /run/vpnmux the status file. When
  ;; a CLI group is configured, chown both to root:<group> with setgid + 0770
  ;; so new files inherit the group — matches what the daemon itself enforces
  ;; on startup. Without a group, fall back to root-only 0700.
  (let ((group (vpnmux-configuration-group config)))
    (with-imported-modules '((guix build utils))
      #~(begin
          (use-modules (guix build utils))
          (let* ((group-name #$(if (string-null? group) #f group))
                 (gid (and group-name
                           (catch #t
                             (lambda () (group:gid (getgrnam group-name)))
                             (lambda _ #f))))
                 (mode (if gid #o2770 #o0700)))
            (for-each (lambda (dir)
                        (mkdir-p dir)
                        (when gid (chown dir 0 gid))
                        (chmod dir mode))
                      '("/run/vpnmux" "/var/lib/vpnmux")))))))

(define (vpnmux-shepherd-service config)
  (let ((vpnmux (vpnmux-configuration-vpnmux config))
        (nft (vpnmux-configuration-nftables config))
        (mullvad (vpnmux-configuration-mullvad config))
        (tailscale (vpnmux-configuration-tailscale config))
        (log-level (vpnmux-configuration-log-level config))
        (group (vpnmux-configuration-group config)))
    (let ((log-env (if (maybe-value-set? log-level)
                       (list #~(string-append "VPNMUX_LOG=" #$log-level))
                       '()))
          ;; VPNMUX_GROUP="" tells the daemon to keep dirs root-only; an unset
          ;; var defaults to "vpnmux" on the Rust side, so we always export it
          ;; explicitly to make the policy unambiguous.
          (group-env (list #~(string-append "VPNMUX_GROUP=" #$group))))
      (list
       (shepherd-service
        (provision '(vpnmux))
        (requirement '(networking user-processes))
        (documentation
         "Arbitrate Mullvad and Tailscale at the netfilter and DNS layer.")
        (respawn? #t)
        (start
         #~(make-forkexec-constructor
            (list #$(file-append vpnmux "/bin/vpnmux") "daemon")
            #:log-file "/var/log/vpnmux.log"
            #:environment-variables
            (append
             (list (string-append "VPNMUX_NFT=" #$(file-append nft "/sbin/nft"))
                   (string-append "VPNMUX_MULLVAD="
                                  #$(file-append mullvad "/bin/mullvad"))
                   (string-append "VPNMUX_TAILSCALE="
                                  #$(file-append tailscale "/bin/tailscale"))
                   #$@group-env
                   #$@log-env)
             (default-environment-variables))))
        (stop #~(make-kill-destructor)))))))

(define vpnmux-service-type
  (service-type
   (name 'vpnmux)
   (extensions
    (list (service-extension shepherd-root-service-type
                             vpnmux-shepherd-service)
          (service-extension profile-service-type
                             (lambda (config)
                               (list (vpnmux-configuration-vpnmux config))))
          (service-extension account-service-type
                             vpnmux-accounts)
          (service-extension activation-service-type
                             vpnmux-activation)
          (service-extension log-rotation-service-type
                             (const (list "/var/log/vpnmux.log")))))
   (default-value (vpnmux-configuration))
   (description
    "Run vpnmux, a control-loop daemon that keeps Mullvad and Tailscale from
conflicting at the netfilter and DNS layer.")))

;;
;; dnclient SERVICE
;;

(define-configuration/no-serialization dnclient-configuration
  (dnclient
   (package dnclient)
   "The @code{dnclient} package to run.")
  (state-dir
   (string "/var/lib/defined")
   "Directory where @command{dnclient} persists its enrollment, certificates
and Nebula config.  Passed as @option{-config}; must be the same directory
that @command{dnclient enroll} was pointed at.")
  (log-file
   (string "/var/log/dnclient.log")
   "File the Shepherd redirects the daemon's output to.")
  (server
   (maybe-string)
   "When set, the control plane to use for API calls, e.g. for a self-hosted
deployment.  Defaults to @url{https://api.defined.net} inside the client.")
  (name
   (maybe-string)
   "When set, the instance name the host was enrolled under.  Only needed when
@command{dnclient enroll} was given @option{-name}; the Shepherd service is
then provisioned as @code{dnclient-@var{name}} instead of @code{dnclient}."))

(define (dnclient-provision config)
  (let ((name (dnclient-configuration-name config)))
    (if (maybe-value-set? name)
        (list (string->symbol (string-append "dnclient-" name)))
        '(dnclient))))

(define (dnclient-activation config)
  ;; Only the state directory: dnclient creates its socket dir under /run
  ;; itself on every start, which it has to since /run is a tmpfs.
  (let ((state-dir (dnclient-configuration-state-dir config)))
    (with-imported-modules '((guix build utils))
      #~(begin
          (use-modules (guix build utils))
          (mkdir-p #$state-dir)
          (chmod #$state-dir #o700)))))

(define (dnclient-shepherd-service config)
  (let ((dnclient (dnclient-configuration-dnclient config))
        (state-dir (dnclient-configuration-state-dir config))
        (log-file (dnclient-configuration-log-file config))
        (server (dnclient-configuration-server config))
        (name (dnclient-configuration-name config)))
    (let ((server-flag (if (maybe-value-set? server)
                           (list "-server" server)
                           '()))
          (name-flag (if (maybe-value-set? name)
                         (list "-name" name)
                         '())))
      (list
       (shepherd-service
        (provision (dnclient-provision config))
        (requirement '(networking user-processes))
        (documentation
         "Run the Defined Networking managed Nebula client.")
        (respawn? #t)
        (start
         #~(make-forkexec-constructor
            (list #$(file-append dnclient "/bin/dnclient") "run"
                  "-config" #$state-dir
                  #$@name-flag
                  #$@server-flag)
            #:log-file #$log-file
            #:environment-variables
            (cons*
             "HOME=/root"
             "SSL_CERT_DIR=/run/current-system/profile/etc/ssl/certs"
             "SSL_CERT_FILE=/run/current-system/profile/etc/ssl/certs/ca-certificates.crt"
             (default-environment-variables))))
        (stop #~(make-kill-destructor)))))))

(define dnclient-service-type
  (service-type
   (name 'dnclient)
   (extensions
    (list (service-extension shepherd-root-service-type
                             dnclient-shepherd-service)
          (service-extension profile-service-type
                             (lambda (config)
                               (list (dnclient-configuration-dnclient config))))
          (service-extension activation-service-type
                             dnclient-activation)
          (service-extension log-rotation-service-type
                             (lambda (config)
                               (list (dnclient-configuration-log-file config))))))
   (default-value (dnclient-configuration))
   (description
    "Run @command{dnclient}, the host agent for Defined Networking's managed
Nebula service, under the Shepherd.  The host still has to be enrolled once by
hand with @command{dnclient enroll -code CODE}; the daemon has nothing to do
until that has happened.")))

;;
;; NetworkManager dispatcher scripts
;;

;; Copied, not symlinked: nm-dispatcher refuses a script that is not owned by
;; root, and store files belong to the build user when guix-daemon runs
;; unprivileged. /etc/NetworkManager is NetworkManager's own writable
;; directory, so etc-service-type cannot place files there either.
(define (network-manager-dispatcher-activation scripts)
  #~(begin
      (use-modules (guix build utils))
      (for-each
       (lambda (entry)
         (let ((target (string-append "/etc/NetworkManager/dispatcher.d/"
                                      (car entry)))
               (script (cadr entry)))
           (mkdir-p (dirname target))
           (false-if-exception (delete-file target))
           (copy-file script target)
           (chown target 0 0)
           (chmod target #o755)))
       '#$scripts)))

(define network-manager-dispatcher-service-type
  (service-type
   (name 'network-manager-dispatcher)
   (extensions
    (list (service-extension activation-service-type
                             network-manager-dispatcher-activation)))
   (compose concatenate)
   (extend append)
   (default-value '())
   (description
    "Install scripts into @file{/etc/NetworkManager/dispatcher.d}, where
NetworkManager runs them as root on every connection change.  The value is a
list of @code{(\"name\" file-like)} entries; a name may carry one of the
dispatcher's subdirectories, such as @code{\"pre-up.d/10-vpn\"}.")))
