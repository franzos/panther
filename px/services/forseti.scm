;;; Package Repository for GNU Guix
;;; Copyright © 2026 Franz Geffke <mail@gofranz.com>

;; Forseti identity stack: Ory Kratos (identity), Ory Hydra (OAuth2/OIDC),
;; and Forseti (the user-facing portal that drives both).
;;
;; Deployment shape: all three daemons serve PLAINTEXT HTTP on loopback. A
;; TLS-terminating reverse proxy fronts the single public origin `base-url`
;; and routes browser traffic to Forseti's public port (3000). Hydra public
;; (4444) and Kratos public (4433) are reached server-to-server; the admin
;; ports (4445 / 4434) and Forseti's internal machine-to-machine listener
;; (8081) MUST NOT be exposed to the public interface.
;;
;; Secrets never go into the world-readable store. Each service reads its
;; DSN, system/cookie/cipher secrets, the audit bearer token, and any SMTP
;; password from an operator-supplied environment-file under
;; `secrets-directory` (default /etc/forseti, root-owned 0600). Shepherd reads
;; that file as root before it drops privileges, and refuses to start the
;; daemon when it's missing. Non-secret env (URLs, log level) comes from the
;; `environment-variables` field.
;;
;; Kratos doesn't expand variables in hooks, so the generated kratos.yml holds
;; a sentinel in place of the audit token. The start code fills the token in to
;; a copy under /var/run that only the Kratos user can read.
;;
;; The identity schema and the audit template are embedded in kratos.yml as
;; base64:// URLs. Both are byte-identical to forseti-config/assets in the
;; Forseti repository; `forseti-config check' compares them.

(define-module (px services forseti)
  #:use-module (gnu services)
  #:use-module (gnu services admin)
  #:use-module (gnu services shepherd)
  #:use-module (gnu services databases)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages databases)
  #:use-module (gnu system shadow)
  #:use-module (guix base64)
  #:use-module (guix gexp)
  #:use-module (guix records)
  #:use-module ((px packages authentication) #:prefix pkg:)
  #:use-module (srfi srfi-1)
  #:use-module (ice-9 binary-ports)
  #:use-module (web uri)

  #:export (ory-kratos-configuration
            ory-kratos-configuration?
            ory-kratos-configuration-package
            ory-kratos-configuration-config-file
            ory-kratos-configuration-environment-variables
            ory-kratos-configuration-environment-file
            ory-kratos-configuration-forseti-environment-file
            ory-kratos-configuration-user
            ory-kratos-configuration-group
            ory-kratos-configuration-log-file
            ory-kratos-configuration-state-directory
            ory-kratos-configuration-requirement
            ory-kratos-configuration-auto-migrate?
            ory-kratos-configuration-dev?
            ory-kratos-service-type

            ory-hydra-configuration
            ory-hydra-configuration?
            ory-hydra-configuration-package
            ory-hydra-configuration-config-file
            ory-hydra-configuration-environment-variables
            ory-hydra-configuration-environment-file
            ory-hydra-configuration-user
            ory-hydra-configuration-group
            ory-hydra-configuration-log-file
            ory-hydra-configuration-state-directory
            ory-hydra-configuration-requirement
            ory-hydra-configuration-auto-migrate?
            ory-hydra-configuration-dev?
            ory-hydra-service-type

            forseti-configuration
            forseti-configuration?
            forseti-configuration-package
            forseti-configuration-config-file
            forseti-configuration-environment-variables
            forseti-configuration-environment-file
            forseti-configuration-user
            forseti-configuration-group
            forseti-configuration-log-file
            forseti-configuration-state-directory
            forseti-configuration-requirement
            forseti-service-type

            forseti-stack-configuration
            forseti-stack-configuration?
            forseti-stack-configuration-base-url
            forseti-stack-configuration-kratos
            forseti-stack-configuration-hydra
            forseti-stack-configuration-forseti
            forseti-stack-configuration-manage-postgres?
            forseti-stack-configuration-postgres-requirement
            forseti-stack-configuration-postgres-host
            forseti-stack-configuration-secrets-directory
            forseti-stack-configuration-enable-dynamic-client-registration?
            forseti-stack-configuration-audit-webhook?
            forseti-stack-configuration-dev?
            forseti-stack-configuration-kratos-log-file
            forseti-stack-configuration-hydra-log-file
            forseti-stack-configuration-forseti-log-file
            forseti-stack-services))

;;
;; Fixed ports for the stack. Local plaintext only.
;;

(define %hydra-public 4444)
(define %hydra-admin 4445)
(define %kratos-public 4433)
(define %kratos-admin 4434)
(define %forseti-public 3000)
(define %forseti-internal 8081)             ;NEVER expose

;; Values are literal.  Shepherd runs without a locale and would garble
;; anything but ASCII.
(define (environment-file-entries file)
  "Return a gexp for the list of KEY=VALUE lines in FILE, which may be #f."
  (if file
      #~(let ((lines (call-with-input-file #$file
                       (@ (ice-9 textual-ports) get-string-all)
                       #:encoding "ISO-8859-1")))
          (let loop ((lines (string-split lines #\newline))
                     (number 1)
                     (entries '()))
            (cond
             ((null? lines) (reverse entries))
             ((or (string-null? (string-trim-both (car lines)))
                  (string-prefix? "#" (string-trim (car lines))))
              (loop (cdr lines) (+ number 1) entries))
             ((string-any (lambda (c) (char>? c #\delete)) (car lines))
              (error (format #f "~a:~a: not ASCII" #$file number)))
             (((@ (ice-9 regex) string-match) "^[A-Za-z_][A-Za-z0-9_]*="
               (car lines))
              (loop (cdr lines) (+ number 1) (cons (car lines) entries)))
             (else
              (error (format #f "~a:~a: not a KEY=VALUE line"
                             #$file number))))))
      #~'()))

(define* (daemon-constructor command #:key user group log-file
                             environment-file (environment-variables '())
                             (directory "/") (wait? #f))
  "Return a gexp for a Shepherd 'start' procedure that runs COMMAND with
ENVIRONMENT-VARIABLES, an alist, and the entries of ENVIRONMENT-FILE.  With
WAIT?, it returns once COMMAND is done, and fails when COMMAND does."
  (let ((arguments
         #~(list (list #$@command)
                 #:user #$user
                 #:group #$group
                 #:directory #$directory
                 #:log-file #$log-file
                 #:environment-variables
                 (append #$(environment-file-entries environment-file)
                         (list #$@(map (lambda (pair)
                                         #~(string-append #$(car pair) "="
                                                          #$(cdr pair)))
                                       environment-variables))
                         (default-environment-variables)))))
    (if wait?
        #~(lambda _
            (zero? (apply spawn-command #$arguments)))
        #~(lambda args
            (apply (apply make-forkexec-constructor #$arguments) args)))))

;;
;; ORY KRATOS
;;

(define-record-type* <ory-kratos-configuration>
  ory-kratos-configuration make-ory-kratos-configuration
  ory-kratos-configuration?
  (package
   ory-kratos-configuration-package
   (default pkg:ory-kratos))
  (config-file
   ory-kratos-configuration-config-file)
  (environment-variables
   ory-kratos-configuration-environment-variables
   (default '()))
  (environment-file
   ory-kratos-configuration-environment-file
   (default "/etc/forseti/kratos.env"))
  ;; When set, config-file holds %audit-token-sentinel and the token comes from
  ;; environment-file or this file.
  (forseti-environment-file
   ory-kratos-configuration-forseti-environment-file
   (default #f))
  (user
   ory-kratos-configuration-user
   (default "ory"))
  (group
   ory-kratos-configuration-group
   (default "ory"))
  (log-file
   ory-kratos-configuration-log-file
   (default "/var/log/kratos.log"))
  (state-directory
   ory-kratos-configuration-state-directory
   (default "/var/lib/ory-kratos"))
  (requirement
   ory-kratos-configuration-requirement
   (default '(postgres)))
  (auto-migrate?
   ory-kratos-configuration-auto-migrate?
   (default #t))
  ;; Pass --dev to the serve command (NOT migrate) so Hydra/Kratos relax the
  ;; https-issuer-over-http boot check; production uses TLS-termination config.
  (dev?
   ory-kratos-configuration-dev?
   (default #f)))

(define-record-type* <ory-hydra-configuration>
  ory-hydra-configuration make-ory-hydra-configuration
  ory-hydra-configuration?
  (package
   ory-hydra-configuration-package
   (default pkg:ory-hydra))
  (config-file
   ory-hydra-configuration-config-file)
  (environment-variables
   ory-hydra-configuration-environment-variables
   (default '()))
  (environment-file
   ory-hydra-configuration-environment-file
   (default "/etc/forseti/hydra.env"))
  (user
   ory-hydra-configuration-user
   (default "ory"))
  (group
   ory-hydra-configuration-group
   (default "ory"))
  (log-file
   ory-hydra-configuration-log-file
   (default "/var/log/hydra.log"))
  (state-directory
   ory-hydra-configuration-state-directory
   (default "/var/lib/ory-hydra"))
  (requirement
   ory-hydra-configuration-requirement
   (default '(postgres)))
  (auto-migrate?
   ory-hydra-configuration-auto-migrate?
   (default #t))
  ;; Pass --dev to the serve command (NOT migrate); see kratos above.
  (dev?
   ory-hydra-configuration-dev?
   (default #f)))

(define-record-type* <forseti-configuration>
  forseti-configuration make-forseti-configuration
  forseti-configuration?
  (package
   forseti-configuration-package
   (default pkg:forseti))
  (config-file
   forseti-configuration-config-file)
  (environment-variables
   forseti-configuration-environment-variables
   (default '()))
  (environment-file
   forseti-configuration-environment-file
   (default "/etc/forseti/forseti.env"))
  (user
   forseti-configuration-user
   (default "forseti"))
  (group
   forseti-configuration-group
   (default "forseti"))
  (log-file
   forseti-configuration-log-file
   (default "/var/log/forseti.log"))
  (state-directory
   forseti-configuration-state-directory
   (default "/var/lib/forseti"))
  (requirement
   forseti-configuration-requirement
   (default '(hydra kratos postgres))))

;;
;; Shared account / activation builders. Both Ory daemons share the "ory"
;; user; Forseti runs as "forseti".
;;

(define (ory-system-account user group home)
  (list (user-group
         (name group)
         (system? #t))
        (user-account
         (name user)
         (group group)
         (system? #t)
         (comment "Ory/Forseti daemon user")
         (home-directory home)
         (shell (file-append shadow "/sbin/nologin")))))

(define (state+log-activation user state-directory log-file)
  (with-imported-modules '((guix build utils))
    #~(begin
        (use-modules (guix build utils))
        (let ((pw (getpwnam #$user)))
          (mkdir-p #$state-directory)
          (chown #$state-directory (passwd:uid pw) (passwd:gid pw))
          (chmod #$state-directory #o750)
          (mkdir-p (dirname #$log-file))))))

;;
;; Kratos shepherd services: a one-shot `migrate sql` and the long-running
;; `serve`.
;;

(define %audit-token-sentinel "@FORSETI_AUDIT_TOKEN@")

(define (kratos-file-with-token config-file user environment-file
                                forseti-environment-file)
  "Return a gexp that writes CONFIG-FILE with the audit token filled in to a
file only USER can read, and evaluates to the name of that file."
  #~(let* ((lookup
            (lambda (key entries)
              ((@ (srfi srfi-1) any)
               (lambda (entry)
                 (and (string-prefix? key entry)
                      (substring entry (string-length key))))
               entries)))
           (token
            (or (lookup "FORSETI_AUDIT_TOKEN="
                        #$(environment-file-entries environment-file))
                (lookup "FORSETI_AUDIT__WEBHOOK_TOKEN="
                        #$(environment-file-entries forseti-environment-file))
                (error (format #f "kratos: no audit token; set \
FORSETI_AUDIT__WEBHOOK_TOKEN in ~a" #$forseti-environment-file))))
           (config
            (call-with-input-file #$config-file
              (@ (ice-9 textual-ports) get-string-all)
              #:encoding "ISO-8859-1"))
           (file "/var/run/kratos.yml"))
      ;; Only characters that are literal in a double-quoted YAML scalar.
      (unless ((@ (ice-9 regex) string-match) "^[A-Za-z0-9._~+/=-]{32,}$" token)
        (error "kratos: the audit token has to be at least 32 characters, \
only letters, digits and ._~+/=-, without quotes or spaces"))
      (let* ((owner (getpwnam #$user))
             ;; Created with mode 0600.
             (port (mkstemp (string-append file ".XXXXXX")))
             (temporary (port-filename port)))
        (set-port-encoding! port "ISO-8859-1")
        (display ((@ (ice-9 string-fun) string-replace-substring)
                  config #$%audit-token-sentinel token)
                 port)
        (chown port (passwd:uid owner) (passwd:gid owner))
        (chmod port #o400)
        (close-port port)
        (rename-file temporary file)
        file)))

(define (ory-kratos-shepherd-service config)
  (match-record config <ory-kratos-configuration>
    (package config-file environment-variables environment-file
     forseti-environment-file
     user group log-file state-directory requirement auto-migrate? dev?)
    (let* ((kratos (file-append package "/bin/kratos"))
           (migrate-prov '(kratos-migrate))
           (constructor (lambda* (command #:key (wait? #f))
                          (daemon-constructor
                           command
                           #:wait? wait?
                           #:user user
                           #:group group
                           #:log-file log-file
                           #:environment-file environment-file
                           #:environment-variables environment-variables))))
      (list
       (shepherd-service
        (documentation "Run the Ory Kratos database migration (one-shot).")
        (provision migrate-prov)
        (requirement (append requirement '(user-processes)))
        (one-shot? #t)
        (start (constructor (list kratos "migrate" "sql" "-e" "--yes"
                                  "-c" config-file)
                            #:wait? #t)))
       (shepherd-service
        (documentation "Run the Ory Kratos identity server.")
        (provision '(kratos))
        (requirement (append requirement
                             (if auto-migrate? migrate-prov '())
                             '(user-processes)))
        ;; Mail stays in the queue without --watch-courier.
        (start (constructor
                (append (list kratos "serve" "--watch-courier" "-c"
                              (if forseti-environment-file
                                  (kratos-file-with-token
                                   config-file user environment-file
                                   forseti-environment-file)
                                  config-file))
                        (if dev? '("--dev") '()))))
        (stop #~(make-kill-destructor #:grace-period 10)))))))

(define (ory-kratos-accounts config)
  (match-record config <ory-kratos-configuration> (user group state-directory)
    (ory-system-account user group state-directory)))

(define (ory-kratos-activation config)
  (match-record config <ory-kratos-configuration> (user state-directory log-file)
    (state+log-activation user state-directory log-file)))

(define (ory-kratos-log-rotations config)
  (list (ory-kratos-configuration-log-file config)))

(define ory-kratos-service-type
  (service-type
   (name 'ory-kratos)
   (description "Run and configure the Ory Kratos identity server.")
   (extensions
    (list (service-extension activation-service-type
                             ory-kratos-activation)
          (service-extension account-service-type
                             ory-kratos-accounts)
          (service-extension shepherd-root-service-type
                             ory-kratos-shepherd-service)
          (service-extension log-rotation-service-type
                             ory-kratos-log-rotations)))
   (default-value #f)))

;;
;; Hydra shepherd services.
;;

(define (ory-hydra-shepherd-service config)
  (match-record config <ory-hydra-configuration>
    (package config-file environment-variables environment-file
     user group log-file state-directory requirement auto-migrate? dev?)
    (let* ((hydra (file-append package "/bin/hydra"))
           (migrate-prov '(hydra-migrate))
           (constructor (lambda* (command #:key (wait? #f))
                          (daemon-constructor
                           command
                           #:wait? wait?
                           #:user user
                           #:group group
                           #:log-file log-file
                           #:environment-file environment-file
                           #:environment-variables environment-variables))))
      (list
       (shepherd-service
        (documentation "Run the Ory Hydra database migration (one-shot).")
        (provision migrate-prov)
        (requirement (append requirement '(user-processes)))
        (one-shot? #t)
        (start (constructor (list hydra "migrate" "sql" "-e" "--yes"
                                  "-c" config-file)
                            #:wait? #t)))
       (shepherd-service
        (documentation "Run the Ory Hydra OAuth2/OIDC server.")
        (provision '(hydra))
        (requirement (append requirement
                             (if auto-migrate? migrate-prov '())
                             '(user-processes)))
        (start (constructor
                (append (list hydra "serve" "all" "-c" config-file)
                        (if dev? '("--dev") '()))))
        (stop #~(make-kill-destructor #:grace-period 10)))))))

(define (ory-hydra-accounts config)
  (match-record config <ory-hydra-configuration> (user group state-directory)
    (ory-system-account user group state-directory)))

(define (ory-hydra-activation config)
  (match-record config <ory-hydra-configuration> (user state-directory log-file)
    (state+log-activation user state-directory log-file)))

(define (ory-hydra-log-rotations config)
  (list (ory-hydra-configuration-log-file config)))

(define ory-hydra-service-type
  (service-type
   (name 'ory-hydra)
   (description "Run and configure the Ory Hydra OAuth2/OIDC server.")
   (extensions
    (list (service-extension activation-service-type
                             ory-hydra-activation)
          (service-extension account-service-type
                             ory-hydra-accounts)
          (service-extension shepherd-root-service-type
                             ory-hydra-shepherd-service)
          (service-extension log-rotation-service-type
                             ory-hydra-log-rotations)))
   (default-value #f)))

;;
;; Forseti. The binary discovers its config via FORSETI_CONFIG_PATH (the env
;; var baked into the v0.1.x binary) and writes state
;; (the default sqlite db, the webhook signing key under data/) relative to
;; the working directory, so it starts in the state directory. The
;; static/ assets are embedded in the binary (served at /static/* regardless
;; of cwd), so no asset directory has to be present at runtime.
;;

(define (forseti-shepherd-service config)
  (match-record config <forseti-configuration>
    (package config-file environment-variables environment-file
     user group log-file state-directory requirement)
    (list
     (shepherd-service
      (documentation "Run the Forseti identity portal.")
      (provision '(forseti))
      (requirement (append requirement '(user-processes)))
      (start (daemon-constructor
              (list (file-append package "/bin/forseti"))
              #:user user
              #:group group
              #:log-file log-file
              #:environment-file environment-file
              #:environment-variables
              `(("FORSETI_CONFIG_PATH" . ,config-file)
                ,@environment-variables)
              #:directory state-directory))
      (stop #~(make-kill-destructor #:grace-period 10))))))

(define (forseti-accounts config)
  (match-record config <forseti-configuration> (user group state-directory)
    (ory-system-account user group state-directory)))

(define (forseti-activation config)
  (match-record config <forseti-configuration> (user state-directory log-file)
    (state+log-activation user state-directory log-file)))

(define (forseti-log-rotations config)
  (list (forseti-configuration-log-file config)))

(define forseti-service-type
  (service-type
   (name 'forseti)
   (description "Run and configure the Forseti identity portal.")
   (extensions
    (list (service-extension activation-service-type
                             forseti-activation)
          (service-extension account-service-type
                             forseti-accounts)
          (service-extension shepherd-root-service-type
                             forseti-shepherd-service)
          (service-extension log-rotation-service-type
                             forseti-log-rotations)))
   (default-value #f)))

;;
;; THE FORSETI STACK META
;;
;; Wires the three daemons from a single public `base-url`. Generates
;; production-shaped config files as file-likes; the operator may override
;; any of the three via the stack record fields.
;;

(define-record-type* <forseti-stack-configuration>
  forseti-stack-configuration make-forseti-stack-configuration
  forseti-stack-configuration?
  (base-url
   forseti-stack-configuration-base-url)              ;required public https origin
  (kratos
   forseti-stack-configuration-kratos
   (default #f))                                       ;file-like override or #f
  (hydra
   forseti-stack-configuration-hydra
   (default #f))
  (forseti
   forseti-stack-configuration-forseti
   (default #f))
  (manage-postgres?
   forseti-stack-configuration-manage-postgres?
   (default #t))
  ;; What the daemons wait for when manage-postgres? is #f.
  (postgres-requirement
   forseti-stack-configuration-postgres-requirement
   (default '(postgres)))
  (postgres-host
   forseti-stack-configuration-postgres-host
   (default "localhost"))
  (secrets-directory
   forseti-stack-configuration-secrets-directory
   (default "/etc/forseti"))
  (enable-dynamic-client-registration?
   forseti-stack-configuration-enable-dynamic-client-registration?
   (default #f))
  (audit-webhook?
   forseti-stack-configuration-audit-webhook?
   (default #t))
  ;; Run the Ory daemons with --dev (relaxes the https-issuer-over-http boot
  ;; refusal). Use #f in production behind a TLS-terminating reverse proxy.
  (dev?
   forseti-stack-configuration-dev?
   (default #f))
  (kratos-log-file
   forseti-stack-configuration-kratos-log-file
   (default "/var/log/kratos.log"))
  (hydra-log-file
   forseti-stack-configuration-hydra-log-file
   (default "/var/log/hydra.log"))
  (forseti-log-file
   forseti-stack-configuration-forseti-log-file
   (default "/var/log/forseti.log")))

(define (base64-url file)
  "Return the contents of FILE, a <local-file>, as a base64:// URL."
  (string-append "base64://"
                 (base64-encode
                  (call-with-input-file (local-file-absolute-file-name file)
                    get-bytevector-all
                    #:binary #t))))

(define %kratos-identity-schema
  (local-file "aux-files/forseti/identity.schema.json"))

(define %kratos-audit-template
  (local-file "aux-files/forseti/audit_event.jsonnet"))

(define (kratos-hooks indent names action)
  "Return a YAML list with the Kratos hooks NAMES, then a web_hook that reports
ACTION to Forseti unless ACTION is #f."
  (string-concatenate
   (map (lambda (line)
          (string-append (make-string indent #\space) line "\n"))
        (append
         (map (lambda (name) (string-append "- hook: " name)) names)
         (if action
             (list "- hook: web_hook"
                   "  config:"
                   (string-append "    url: http://127.0.0.1:"
                                  (number->string %forseti-internal)
                                  "/internal/audit/kratos?action=" action)
                   "    method: POST"
                   (string-append "    body: "
                                  (base64-url %kratos-audit-template))
                   "    response:"
                   "      ignore: true"
                   "    auth:"
                   "      type: api_key"
                   "      config:"
                   "        name: Authorization"
                   (string-append "        value: \"Bearer "
                                  %audit-token-sentinel "\"")
                   "        in: header")
             '())))))

(define (kratos-config base-url audit?)
  (define (after-method method names action)
    (if (or audit? (pair? names))
        (string-append "        " method ":\n"
                       "          hooks:\n"
                       (kratos-hooks 12 names (and audit? action)))
        ""))

  (define (after-flow action)
    (if audit?
        (string-append "      after:\n"
                       "        hooks:\n"
                       (kratos-hooks 10 '() action))
        ""))

  (define relying-party
    (string-append
     "        rp:\n"
     "          id: " (uri-host (string->uri base-url)) "\n"
     "          display_name: forseti\n"
     "          origins:\n"
     "            - " base-url "\n"))

  ;; Production-shaped Kratos config. DSN and `secrets.*` come from env
  ;; (DSN / SECRETS_COOKIE / SECRETS_CIPHER / COURIER_SMTP_CONNECTION_URI) so
  ;; they stay out of the store.
  ;; Public/admin base URLs are loopback; the proxy fronts base-url.
  (plain-file
   "kratos.yml"
   (string-append
    "serve:\n"
    "  public:\n"
    "    host: 127.0.0.1\n"
    "    port: " (number->string %kratos-public) "\n"
    ;; Shape 1: Kratos public mounts under /kratos; the proxy strips the prefix.
    "    base_url: " base-url "/kratos\n"
    "    cors:\n"
    "      enabled: true\n"
    "      allowed_origins:\n"
    "        - " base-url "\n"
    "      allowed_methods: [POST, GET, PUT, PATCH, DELETE]\n"
    "      allowed_headers: [Authorization, Cookie, Content-Type]\n"
    "      exposed_headers: [Content-Type, Set-Cookie]\n"
    "  admin:\n"
    "    host: 127.0.0.1\n"
    "    port: " (number->string %kratos-admin) "\n"
    "    base_url: http://127.0.0.1:" (number->string %kratos-admin) "/\n"
    "session:\n"
    "  whoami:\n"
    "    required_aal: highest_available\n"
    "selfservice:\n"
    "  default_browser_return_url: " base-url "/\n"
    "  allowed_return_urls:\n"
    "    - " base-url "\n"
    "  methods:\n"
    "    password:\n"
    "      enabled: true\n"
    "    code:\n"
    "      enabled: true\n"
    "      config:\n"
    "        lifespan: 15m\n"
    "    link:\n"
    "      enabled: true\n"
    "      config:\n"
    "        lifespan: 15m\n"
    "    totp:\n"
    "      enabled: true\n"
    "      config:\n"
    "        issuer: forseti\n"
    "    lookup_secret:\n"
    "      enabled: true\n"
    "    webauthn:\n"
    "      enabled: true\n"
    "      config:\n"
    "        passwordless: false\n"
    relying-party
    "    passkey:\n"
    "      enabled: true\n"
    "      config:\n"
    relying-party
    "  flows:\n"
    "    error:\n"
    "      ui_url: " base-url "/error\n"
    "    settings:\n"
    "      ui_url: " base-url "/settings\n"
    "      privileged_session_max_age: 15m\n"
    "      required_aal: highest_available\n"
    "      after:\n"
    (after-method "password" '("revoke_active_sessions") "password.changed")
    (after-method "totp" '() "mfa.totp.enrolled")
    (after-method "lookup_secret" '() "mfa.lookup.regenerated")
    (after-method "webauthn" '() "mfa.webauthn.added")
    (after-method "profile" '() "profile.updated")
    "    recovery:\n"
    "      enabled: true\n"
    "      ui_url: " base-url "/recovery\n"
    (after-flow "password.recovered")
    "    verification:\n"
    "      enabled: true\n"
    "      ui_url: " base-url "/verification\n"
    (after-flow "verification.completed")
    "    logout:\n"
    "      after:\n"
    "        default_browser_return_url: " base-url "/login\n"
    "    login:\n"
    "      ui_url: " base-url "/login\n"
    "      lifespan: 10m\n"
    "      after:\n"
    (string-concatenate
     (map (lambda (method)
            (after-method method '("require_verified_address") "auth.login"))
          '("password" "passkey")))
    "    registration:\n"
    "      lifespan: 10m\n"
    "      ui_url: " base-url "/registration\n"
    "      after:\n"
    (string-concatenate
     (map (lambda (method)
            (after-method method '("session" "show_verification_ui")
                          "identity.created"))
          '("password" "passkey" "webauthn" "code")))
    "log:\n"
    "  level: info\n"
    "  format: json\n"
    "  leak_sensitive_values: false\n"
    "ciphers:\n"
    "  algorithm: xchacha20-poly1305\n"
    "hashers:\n"
    "  algorithm: bcrypt\n"
    "  bcrypt:\n"
    "    cost: 12\n"
    "identity:\n"
    "  default_schema_id: default\n"
    "  schemas:\n"
    "    - id: default\n"
    "      url: " (base64-url %kratos-identity-schema) "\n")))

(define (hydra-config base-url dcr?)
  ;; Issuer + login/consent/logout/device URLs all point at the public origin.
  ;; DSN and `secrets.system` come from env (DSN / SECRETS_SYSTEM).
  (plain-file
   "hydra.yml"
   (string-append
    "serve:\n"
    "  cookies:\n"
    "    secure: true\n"
    "    same_site_mode: Lax\n"
    "  public:\n"
    "    host: 127.0.0.1\n"
    "    port: " (number->string %hydra-public) "\n"
    ;; Trust a loopback TLS-terminating reverse proxy: Hydra serves plain http
    ;; but accepts the https issuer when X-Forwarded-Proto comes from these CIDRs
    ;; (key path verified against ory.com/docs/hydra/configuration).
    "    tls:\n"
    "      allow_termination_from:\n"
    "        - 127.0.0.1/32\n"
    "        - ::1/128\n"
    "  admin:\n"
    "    host: 127.0.0.1\n"
    "    port: " (number->string %hydra-admin) "\n"
    "urls:\n"
    "  self:\n"
    ;; Shape 1 (path-prefixed): issuer and public carry the /hydra prefix so
    ;; discovery advertises base-url/hydra/... endpoints; the reverse proxy
    ;; strips the prefix before Hydra (which does not honour subpath mounting).
    ;; consent/login/logout/device and the DCR url stay at root: Forseti serves
    ;; those.
    "    issuer: " base-url "/hydra\n"
    "    public: " base-url "/hydra\n"
    "  consent: " base-url "/oauth/consent\n"
    "  login:   " base-url "/oauth/login\n"
    "  logout:  " base-url "/oauth/logout\n"
    "  device:\n"
    "    verification: " base-url "/oauth/device\n"
    "    success:      " base-url "/oauth/device/done\n"
    "oidc:\n"
    "  subject_identifiers:\n"
    ;; Hydra v26 rejects `pairwise' in supported_types unless a pairwise salt
    ;; is also configured; `public' alone is the valid default here.
    "    supported_types: [public]\n"
    (if dcr?
        (string-append
         "  dynamic_client_registration:\n"
         "    enabled: true\n"
         "    default_scope:\n"
         "      - openid\n"
         "      - offline\n"
         "      - offline_access\n"
         "webfinger:\n"
         "  oidc_discovery:\n"
         "    client_registration_url: " base-url "/oauth2/register\n")
        "")
    "oauth2:\n"
    "  expose_internal_errors: false\n"
    "  pkce:\n"
    "    enforced_for_public_clients: true\n"
    "strategies:\n"
    "  access_token: jwt\n"
    "ttl:\n"
    "  access_token: 5m\n"
    "  device_user_code: 10m\n")))

(define (forseti-config base-url)
  ;; Forseti TOML. Secrets (audit token, cookie secret, db DSN, SMTP password)
  ;; come from FORSETI_* env overrides supplied by the env-file, not here.
  (plain-file
   "config.toml"
   (string-append
    "[kratos]\n"
    "public_url = \"http://127.0.0.1:" (number->string %kratos-public) "\"\n"
    "admin_url  = \"http://127.0.0.1:" (number->string %kratos-admin) "\"\n"
    "[hydra]\n"
    "public_url = \"http://127.0.0.1:" (number->string %hydra-public) "\"\n"
    "admin_url  = \"http://127.0.0.1:" (number->string %hydra-admin) "\"\n"
    "[self]\n"
    "url = \"" base-url "\"\n"
    "bind = \"127.0.0.1:" (number->string %forseti-public) "\"\n"
    "[brand]\n"
    "name          = \"Forseti\"\n"
    "support_email = \"support@example.com\"\n"
    "[internal]\n"
    "bind = \"127.0.0.1:" (number->string %forseti-internal) "\"\n"
    "[posix]\n"
    ;; Must equal Hydra's issuer (Shape 1: the /hydra-prefixed origin).
    "hydra_issuer = \"" base-url "/hydra\"\n"
    ;; [audit].webhook_token and [security].cookie_secret come from the
    ;; env-file (FORSETI_AUDIT__WEBHOOK_TOKEN / FORSETI_SECURITY__COOKIE_SECRET).
    )))

(define (forseti-stack-services config)
  (match-record config <forseti-stack-configuration>
    (base-url kratos hydra forseti manage-postgres? postgres-requirement
     postgres-host
     secrets-directory enable-dynamic-client-registration? audit-webhook?
     dev? kratos-log-file hydra-log-file forseti-log-file)
    (let* ((kratos-file (or kratos
                            (kratos-config base-url audit-webhook?)))
           (hydra-file (or hydra (hydra-config
                                  base-url
                                  enable-dynamic-client-registration?)))
           (forseti-file (or forseti (forseti-config base-url)))
           (postgres (if manage-postgres?
                         '(postgres-roles)
                         postgres-requirement))
           (envf (lambda (name)
                   (string-append secrets-directory "/" name)))
           ;; Unix-socket peer auth: the daemon runs as the OS user whose name
           ;; equals the PG role, so the DSN carries no password and is NOT a
           ;; secret. The explicit `user@' makes the driver connect as that role
           ;; rather than guessing from the environment. The pool-tuning params
           ;; (max_conns/max_idle_conns) are intentionally omitted: with them in
           ;; the socket DSN, kratos migrate did not persist to the kratos
           ;; database (verified in the VM test), while the plain form does.
           (kratos-dsn
            "postgres://kratos@/kratos?host=/var/run/postgresql&sslmode=disable")
           (hydra-dsn
            "postgres://hydra@/hydra?host=/var/run/postgresql&sslmode=disable"))
      (append
       (if manage-postgres?
           (list
            (service postgresql-service-type
                     (postgresql-configuration
                      (postgresql postgresql)))
            (service postgresql-role-service-type
                     (postgresql-role-configuration
                      (roles
                       (list (postgresql-role
                              (name "kratos")
                              (create-database? #t))
                             (postgresql-role
                              (name "hydra")
                              (create-database? #t))
                             ;; Forseti uses sqlite under its state dir unless
                             ;; FORSETI_DATABASE__URL is supplied; the role/db
                             ;; is created anyway for future use.
                             (postgresql-role
                              (name "forseti")
                              (create-database? #t)))))))
           '())
       (list
        (service ory-kratos-service-type
                 (ory-kratos-configuration
                  (config-file kratos-file)
                  (environment-variables `(("DSN" . ,kratos-dsn)))
                  (environment-file (envf "kratos.env"))
                  (forseti-environment-file
                   (and audit-webhook? (not kratos) (envf "forseti.env")))
                  (user "kratos")
                  (group "kratos")
                  (log-file kratos-log-file)
                  (dev? dev?)
                  (requirement postgres)))
        (service ory-hydra-service-type
                 (ory-hydra-configuration
                  (config-file hydra-file)
                  (environment-variables `(("DSN" . ,hydra-dsn)))
                  (environment-file (envf "hydra.env"))
                  (user "hydra")
                  (group "hydra")
                  (log-file hydra-log-file)
                  (dev? dev?)
                  (requirement postgres)))
        (service forseti-service-type
                 (forseti-configuration
                  (config-file forseti-file)
                  (environment-file (envf "forseti.env"))
                  (user "forseti")
                  (group "forseti")
                  (log-file forseti-log-file)
                  (requirement `(hydra kratos ,@postgres)))))))))
