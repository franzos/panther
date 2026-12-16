;;; Package Repository for GNU Guix
;;; Copyright © 2025 Danny Milosavljevic <dannym@friendly-machines.com>
;;; Copyright © 2026 Franz Geffke <mail@gofranz.com>

(define-module (px services opensnitch)
  #:use-module (gnu packages guile)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (gnu services configuration)
  #:use-module (gnu services shepherd)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (guix records)
  #:use-module ((px packages networking) #:select (opensnitch-daemon))
  #:export (opensnitch-configuration
            opensnitch-configuration?
            opensnitch-service-type))

(define (package-or-false? value)
  (or (package? value) (not value)))

(define-configuration/no-serialization opensnitch-configuration
  (opensnitch
   (package opensnitch-daemon)
   "The @code{opensnitch-daemon} package to use.")

  ;; Server settings
  (server-address
   (string "unix:///tmp/osui.sock")
   "Address for the UI to connect to the daemon.")
  (server-log-file
   (string "/var/log/opensnitchd.log")
   "Path to the daemon log file.")

  ;; Authentication settings
  (authentication-type
   (string "simple")
   "Authentication type for UI-daemon communication.")
  (tls-ca-cert
   (string "")
   "Path to TLS CA certificate.")
  (tls-server-cert
   (string "")
   "Path to TLS server certificate.")
  (tls-client-cert
   (string "")
   "Path to TLS client certificate.")
  (tls-client-key
   (string "")
   "Path to TLS client key.")
  (tls-skip-verify?
   (boolean #f)
   "Whether to skip TLS verification.")
  (tls-client-auth-type
   (string "no-client-cert")
   "TLS client authentication type.")

  ;; Default behavior
  (default-action
   (string "allow")
   "Default action for connections: @code{\"allow\"} or @code{\"deny\"}.")
  (default-duration
   (string "once")
   "Default duration for rules: @code{\"once\"}, @code{\"until-restart\"},
@code{\"always\"}, etc.")
  (intercept-unknown?
   (boolean #f)
   "Whether to intercept connections from unknown processes.")

  ;; Process monitoring
  (proc-monitor-method
   (string "ebpf")
   "Method for monitoring processes: @code{\"ebpf\"}, @code{\"proc\"}, or
@code{\"audit\"}.")

  ;; Logging
  (log-level
   (integer 2)
   "Log level: -1=trace, 0=debug, 1=info, 2=important, 3=warning, 4=error,
5=fatal.  Messages below the level are not logged.")
  (log-utc?
   (boolean #t)
   "Whether to log timestamps in UTC.")
  (log-micro?
   (boolean #f)
   "Whether to include microseconds in log timestamps.")

  ;; Firewall settings
  (firewall
   (string "nftables")
   "Firewall backend: @code{\"nftables\"} or @code{\"iptables\"}.")
  (fw-config-path
   (string "/etc/opensnitchd/system-fw.json")
   "Path to the system firewall configuration file.")
  (fw-monitor-interval
   (string "15s")
   "Interval for monitoring firewall rules.")
  (fw-queue-bypass?
   (boolean #t)
   "Whether to bypass the queue when the daemon is not running.")

  ;; Rules settings
  (rules-path
   (string "/etc/opensnitchd/rules/")
   "Directory where firewall rules are stored.")
  (rules-enable-checksums?
   (boolean #f)
   "Whether to enable checksums for rules.")

  ;; eBPF settings
  (ebpf-modules
   (package-or-false #f)
   "Package providing the eBPF modules under @file{lib/opensnitchd/ebpf}, such
as @code{opensnitch-ebpf-modules}, or @code{#f} to let the daemon search its
default locations.  The modules only load into the kernel they were built
against.")
  (ebpf-events-workers
   (integer 8)
   "Number of eBPF event worker threads.")
  (ebpf-queue-events-size
   (integer 0)
   "Size of the eBPF events queue (0 = default).")

  ;; Statistics settings
  (stats-max-events
   (integer 250)
   "Maximum number of events to keep in statistics.")
  (stats-max-stats
   (integer 25)
   "Maximum number of statistics entries.")
  (stats-workers
   (integer 6)
   "Number of statistics worker threads.")

  ;; Internal settings
  (internal-gc-percent
   (integer 100)
   "Go garbage collector percentage.")
  (internal-flush-conns-on-start?
   (boolean #t)
   "Whether to flush existing connections on daemon start."))

(define (opensnitch-config-file config)
  "Return a file-like object for the OpenSnitch configuration."
  (match-record config <opensnitch-configuration>
    (server-address server-log-file
     authentication-type tls-ca-cert tls-server-cert tls-client-cert
     tls-client-key tls-skip-verify? tls-client-auth-type
     default-action default-duration intercept-unknown?
     proc-monitor-method log-level log-utc? log-micro?
     firewall fw-config-path fw-monitor-interval fw-queue-bypass?
     rules-path rules-enable-checksums?
     ebpf-modules ebpf-events-workers ebpf-queue-events-size
     stats-max-events stats-max-stats stats-workers
     internal-gc-percent internal-flush-conns-on-start?)
    (computed-file
     "opensnitch-config.json"
     (with-extensions (list guile-json-4)
       #~(begin
           (use-modules (json))
           (call-with-output-file #$output
             (lambda (port)
               (scm->json
                `((Server . ((Address . #$server-address)
                             (Authentication . ((Type . #$authentication-type)
                                                (TLSOptions . ((CACert . #$tls-ca-cert)
                                                               (ServerCert . #$tls-server-cert)
                                                               (ClientCert . #$tls-client-cert)
                                                               (ClientKey . #$tls-client-key)
                                                               (SkipVerify . #$tls-skip-verify?)
                                                               (ClientAuthType . #$tls-client-auth-type)))))
                             (LogFile . #$server-log-file)))
                  (DefaultAction . #$default-action)
                  (DefaultDuration . #$default-duration)
                  (InterceptUnknown . #$intercept-unknown?)
                  (ProcMonitorMethod . #$proc-monitor-method)
                  (LogLevel . #$log-level)
                  (LogUTC . #$log-utc?)
                  (LogMicro . #$log-micro?)
                  (Firewall . #$firewall)
                  (FwOptions . ((ConfigPath . #$fw-config-path)
                                (MonitorInterval . #$fw-monitor-interval)
                                (QueueBypass . #$fw-queue-bypass?)))
                  (Rules . ((Path . #$rules-path)
                            (EnableChecksums . #$rules-enable-checksums?)))
                  (Ebpf . ((ModulesPath . #$(if ebpf-modules
                                                (file-append ebpf-modules
                                                             "/lib/opensnitchd/ebpf")
                                                ""))
                           (EventsWorkers . #$ebpf-events-workers)
                           (QueueEventsSize . #$ebpf-queue-events-size)))
                  (Stats . ((MaxEvents . #$stats-max-events)
                            (MaxStats . #$stats-max-stats)
                            (Workers . #$stats-workers)))
                  (Internal . ((GCPercent . #$internal-gc-percent)
                               (FlushConnsOnStart . #$internal-flush-conns-on-start?))))
                port
                #:pretty #t))))))))

(define (opensnitch-activation config)
  "Return the activation gexp for CONFIG."
  (match-record config <opensnitch-configuration>
    (opensnitch rules-path fw-config-path)
    (with-imported-modules '((guix build utils))
      #~(begin
          (use-modules (guix build utils))
          (mkdir-p #$rules-path)
          ;; The UI edits this file, so it lives outside the store.
          (unless (file-exists? #$fw-config-path)
            (mkdir-p (dirname #$fw-config-path))
            (copy-file #$(file-append opensnitch
                                      "/etc/opensnitchd/system-fw.json")
                       #$fw-config-path)
            (chmod #$fw-config-path #o644))))))

(define (opensnitch-shepherd-service config)
  (match-record config <opensnitch-configuration>
    (opensnitch server-log-file)
    (list (shepherd-service
           (documentation "Run the OpenSnitch application firewall daemon.")
           (provision '(opensnitch))
           (requirement '(user-processes networking))
           (start #~(make-forkexec-constructor
                     (list #$(file-append opensnitch "/sbin/opensnitchd")
                           "-config-file" #$(opensnitch-config-file config))
                     #:log-file #$server-log-file))
           (stop #~(make-kill-destructor))))))

(define opensnitch-service-type
  (service-type
   (name 'opensnitch)
   (description "Run the OpenSnitch application firewall daemon.")
   (extensions
    (list (service-extension shepherd-root-service-type
                             opensnitch-shepherd-service)
          (service-extension activation-service-type
                             opensnitch-activation)
          (service-extension profile-service-type
                             (compose list opensnitch-configuration-opensnitch))))
   (default-value (opensnitch-configuration))))
