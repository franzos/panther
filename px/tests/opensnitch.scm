;;; Package Repository for GNU Guix
;;; Copyright © 2026 Franz Geffke <mail@gofranz.com>

;; guix build -L . -e '(@ (px tests opensnitch) %test-opensnitch-ebpf)'

(define-module (px tests opensnitch)
  #:use-module (px packages networking)
  #:use-module (px services opensnitch)
  #:use-module (gnu packages curl)
  #:use-module (gnu packages linux)
  #:use-module (gnu tests)
  #:use-module (gnu system)
  #:use-module (gnu system vm)
  #:use-module (gnu services)
  #:use-module (gnu services base)
  #:use-module (guix gexp)
  #:export (%test-opensnitch-ebpf))

(define %modules-directory
  (file-append opensnitch-ebpf-modules "/lib/opensnitchd/ebpf"))

;; Without a matching rule, a connection is logged without its process path.
(define %allow-qemu-host-rule
  (plain-file "zz-allow-qemu-host.json"
              "{
  \"name\": \"zz-allow-qemu-host\",
  \"description\": \"Allow connections to the QEMU user-network host.\",
  \"action\": \"allow\",
  \"duration\": \"always\",
  \"operator\": {
    \"operand\": \"dest.ip\",
    \"data\": \"10.0.2.2\",
    \"type\": \"simple\",
    \"list\": [],
    \"sensitive\": false
  },
  \"enabled\": true,
  \"precedence\": false,
  \"nolog\": false
}
"))

(define %opensnitch-os
  (operating-system
    (inherit %simple-os)
    (kernel linux-libre)
    (packages (cons curl %base-packages))
    (services
     (cons* (service static-networking-service-type
                     (list %qemu-static-networking))
            (service opensnitch-service-type
                     (opensnitch-configuration
                      (ebpf-modules opensnitch-ebpf-modules)
                      (log-level 0)))
            (extra-special-file "/etc/opensnitchd/rules/zz-allow-qemu-host.json"
                                %allow-qemu-host-rule)
            %base-services))))

(define (run-opensnitch-ebpf-test)
  (define os
    (marionette-operating-system
     %opensnitch-os
     #:imported-modules '((gnu services herd)
                          (guix combinators))))

  (define vm
    (virtual-machine
     (operating-system os)
     (memory-size 1024)))

  (define test
    (with-imported-modules '((gnu build marionette))
      #~(begin
          (use-modules (srfi srfi-1)
                       (srfi srfi-64)
                       (srfi srfi-13)
                       (gnu build marionette))

          (define marionette
            (make-marionette (list #$vm)))

          (define log-file "/var/log/opensnitchd.log")
          (define modules #$%modules-directory)
          (define curl #$(file-append curl "/bin/curl"))
          (define alias-curl "/gnu/store/curl/bin/curl")

          (define (read-log)
            (marionette-eval
             `(begin
                (use-modules (ice-9 textual-ports))
                (if (file-exists? ,log-file)
                    (call-with-input-file ,log-file get-string-all)
                    ""))
             marionette))

          (define (log-lines)
            (string-split (read-log) #\newline))

          (define (wait-for-log pred seconds)
            (let loop ((i seconds))
              (cond
               ((pred (read-log)) #t)
               ((> i 0) (sleep 1) (loop (- i 1)))
               (else #f))))

          (define (module-loaded? text object)
            (string-contains text
                             (string-append "[eBPF] module loaded: "
                                            modules "/" object)))

          (define (all-modules-loaded? text)
            (every (lambda (object) (module-loaded? text object))
                   '("opensnitch.o" "opensnitch-procs.o" "opensnitch-dns.o")))

          ;; Exec events also carry the path and the URL.
          (define (connection-line? line)
            (and (string-contains line " => ")
                 (string-contains line ", mark: ")))

          (define (curl-line? line)
            (and (connection-line? line)
                 (string-contains line "10.0.2.2")
                 (string-contains line "curl")))

          (define (nft-ruleset)
            (marionette-eval
             '(begin
                (use-modules (ice-9 popen) (ice-9 textual-ports))
                (let* ((port (open-pipe* OPEN_READ
                                         #$(file-append nftables "/sbin/nft")
                                         "list" "ruleset"))
                       (out (get-string-all port)))
                  (close-pipe port)
                  out))
             marionette))

          (test-runner-current (system-test-runner #$output))
          (test-begin "opensnitch-ebpf")

          (test-assert "service running"
            (marionette-eval
             '(begin
                (use-modules (gnu services herd) (srfi srfi-1))
                (start-service 'opensnitch)
                (let ((s (find (lambda (s)
                                 (memq 'opensnitch (live-service-provision s)))
                               (current-services))))
                  (and s (live-service-running s) #t)))
             marionette))

          (test-assert "system firewall configuration seeded"
            (marionette-eval
             '(file-exists? "/etc/opensnitchd/system-fw.json")
             marionette))

          ;; Debug level enables verifier logging, which slows loading.
          (test-assert "eBPF modules loaded from the modules package"
            (wait-for-log
             (lambda (text)
               (and (all-modules-loaded? text)
                    (string-contains text "Process monitor method ebpf")))
             120))

          (test-assert "no /proc monitor fallback"
            (not (string-contains (read-log) "Process monitor method /proc")))

          (test-assert "interception rules installed"
            (let loop ((i 30))
              (let ((ruleset (nft-ruleset)))
                (cond
                 ((and (string-contains ruleset "table inet opensnitch")
                       (string-contains ruleset "queue"))
                  #t)
                 ((> i 0) (sleep 1) (loop (- i 1)))
                 (else (pk 'nft-ruleset ruleset) #f)))))

          ;; Retries keep the process alive past its exec event.
          (define curl-pid
            (marionette-eval
             `(let ((pid (primitive-fork)))
                (if (zero? pid)
                    (dynamic-wind
                      (const #t)
                      (lambda ()
                        (let ((null (open-fdes "/dev/null" O_RDWR)))
                          (dup2 null 0) (dup2 null 1) (dup2 null 2))
                        (execl ,curl "curl" "-s" "-o" "/dev/null"
                               "--connect-timeout" "2" "--retry" "10"
                               "--retry-connrefused" "--retry-delay" "1"
                               "http://10.0.2.2/"))
                      (lambda () (primitive-exit 127)))
                    pid))
             marionette))

          (test-assert "connection reported under the store alias"
            (wait-for-log
             (lambda (text)
               (any (lambda (line)
                      (and (connection-line? line)
                           (string-contains line alias-curl)
                           (string-contains line "10.0.2.2")))
                    (string-split text #\newline)))
             30))

          (marionette-eval `(waitpid ,curl-pid) marionette)

          (test-assert "no connection line with the store path of curl"
            (not (any (lambda (line)
                        (and (curl-line? line)
                             (string-contains line curl)))
                      (log-lines))))

          (test-assert "connection attributed through eBPF"
            (let ((text (read-log)))
              (not (or (string-contains text "PID not found via eBPF")
                       (string-contains text "not in cache, NOR in execEvents")))))

          (pk 'opensnitchd-log (read-log))

          (test-end))))

  (gexp->derivation "opensnitch-ebpf-test" test))

(define %test-opensnitch-ebpf
  (system-test
   (name "opensnitch-ebpf")
   (description
    "Boot a Guix System on linux-libre running the OpenSnitch daemon with the
eBPF process monitor and @code{opensnitch-ebpf-modules}, then assert the three
eBPF objects load, the eBPF monitor is used, and a connection from
@command{curl} started by its store path is reported under
@file{/gnu/store/curl/bin/curl}.")
   (value (run-opensnitch-ebpf-test))))
