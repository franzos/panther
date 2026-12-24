;;; Package Repository for GNU Guix
;;; Copyright © 2021-2025 Franz Geffke <mail@gofranz.com>

(define-module (px packages mail)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (guix packages)
  #:use-module (guix download)
  #:use-module (guix gexp)
  #:use-module (guix git-download)
  #:use-module (guix base32)
  #:use-module (guix build-system cargo)
  #:use-module (guix build-system trivial)
  #:use-module (gnu packages)
  #:use-module (gnu packages base)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages jemalloc)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages node)
  #:use-module (gnu packages nss)
  #:use-module (gnu packages rust)
  #:use-module (gnu packages sqlite)
  #:use-module (px packages node)
  #:use-module (px self))

(define-public himalaya
  (package
    (name "himalaya")
    (version "3.0.0")
    (source
     (origin
       (method url-fetch)
       (uri (crate-uri "himalaya" version))
       (file-name (string-append name "-" version ".tar.gz"))
       (sha256
        (base32 "0chj6gs833m44wjspjp184g0rd6wbiwinran7ydvnck9nr7k89qk"))))
    (build-system cargo-build-system)
    (arguments
     `(#:install-source? #f
       #:tests? #f
       #:rust ,rust-1.95
       #:features '("maildir")))
    (native-inputs (list pkg-config))
    (inputs (cons* sqlite-next (px-cargo-inputs 'himalaya)))
    (home-page "https://pimalaya.org/")
    (synopsis "CLI to manage emails")
    (description
     "Himalaya is a command-line interface for managing emails, providing a
modern and efficient way to interact with email accounts.  It supports IMAP,
SMTP, JMAP, ManageSieve, the Gmail and Microsoft Graph APIs, as well as local
Maildir, mbox and pimdir stores.  IMAP and SMTP authentication includes XOAUTH2
and OAUTHBEARER.")
    (license (list license:expat license:asl2.0))))

(define bichon-version "2.4.10")

(define bichon-source
  (origin
    (method git-fetch)
    (uri (git-reference
          (url "https://github.com/rustmailer/bichon")
          (commit bichon-version)))
    (file-name (git-file-name "bichon" bichon-version))
    (sha256
     (base32 "1c6rg9wk3qhbmybdylpfi98mp3nq33l9ygka89gfrbdknvcagx9r"))
    (snippet
        #~(begin
            (use-modules (guix build utils)
                         (ice-9 regex)
                         (ice-9 rdelim))
            ;; Set a fixed GIT_HASH since git isn't available during build
            (substitute* "crates/server/build.rs"
              (("Command::new\\(\"git\"\\)")
               "Command::new(\"echo\")")
              (("\\.args\\(&?\\[\"rev-parse.*\\]\\)")
               (string-append ".arg(\"" #$bichon-version "\")")))
            ;; Replace git deps with path deps (multi-line: read/regex/write)
            (define (rewrite-file path pattern replacement)
              (let* ((content (call-with-input-file path
                                (lambda (p)
                                  (let loop ((acc ""))
                                    (let ((line (read-line p 'concat)))
                                      (if (eof-object? line)
                                          acc
                                          (loop (string-append acc line)))))))))
                (chmod path #o644)
                (call-with-output-file path
                  (lambda (port)
                    (display (regexp-substitute/global
                              #f pattern content
                              'pre replacement 'post)
                             port)))))
            (rewrite-file "crates/core/Cargo.toml"
                          "outlook-pst = \\{ git[^}]+\\}"
                          "outlook-pst = { path = \"../../vendored-git/outlook-pst\" }")
            (rewrite-file "crates/cli/Cargo.toml"
                          "outlook-pst = \\{ git[^}]+\\}"
                          "outlook-pst = { path = \"../../vendored-git/outlook-pst\" }")))))

;; Build the Vite/TypeScript frontend in a fixed-output (network-enabled,
;; hash-pinned) derivation; its dist/ is embedded by RustEmbed in the server.
(define bichon-web-dist
  (computed-file
   ;; With the version, a stale hash fails instead of bringing back the old
   ;; frontend.
   (string-append "bichon-web-dist-" bichon-version)
   (with-imported-modules '((guix build utils))
     #~(begin
         (use-modules (guix build utils))
         (setenv "PATH" (string-append #$node "/bin:" #$pnpm-9 "/bin:"
                                       (getenv "PATH")))
         (setenv "HOME" "/tmp")
         (setenv "SSL_CERT_DIR" (string-append #$nss-certs "/etc/ssl/certs"))
         (setenv "SSL_CERT_FILE"
                 (string-append #$nss-certs "/etc/ssl/certs/ca-certificates.crt"))
         (copy-recursively (string-append #$bichon-source "/web") "/tmp/web")
         (with-directory-excursion "/tmp/web"
           ;; build-meta.json would otherwise carry the build time.
           (substitute* "vite.config.ts"
             (("new Date\\(\\)\\.toISOString\\(\\)")
              "new Date(0).toISOString()"))
           ;; Skip native postinstall scripts (@swc/core, @parcel/watcher,
           ;; esbuild); the prebuilt platform binaries are installed anyway.
           (invoke "pnpm" "install" "--frozen-lockfile" "--ignore-scripts")
           ;; Run vite directly: the build script's `tsc -b` type-check gets
           ;; killed in the sandbox and isn't needed to emit dist/.
           (invoke "node" "node_modules/vite/bin/vite.js" "build"))
         (copy-recursively "/tmp/web/dist" #$output)))
   #:options `(#:hash-algo sha256
               #:hash ,(base32 "06sv32hkp8lmdh2rccb4fa50pmrg0lwfmv5aigvr0cb5rp545lqr")
               #:recursive? #t)))

(define-public bichon
  (package
    (name "bichon")
    (version bichon-version)
    (source bichon-source)
    (build-system cargo-build-system)
    (arguments
     `(#:install-source? #f
       #:tests? #f
       #:rust ,rust-1.98
       #:cargo-install-paths
       '("crates/server" "crates/cli" "crates/admin")
       #:phases
       (modify-phases %standard-phases
         ;; The winapi *-windows-gnu crates ship prebuilt .a files.
         (delete 'check-for-pregenerated-files)
         (add-before 'build 'use-system-jemalloc
           (lambda* (#:key inputs #:allow-other-keys)
             (setenv "CARGO_FEATURE_UNPREFIXED_MALLOC_ON_SUPPORTED_PLATFORMS" "1")
             (setenv "JEMALLOC_OVERRIDE"
                     (search-input-file inputs "/lib/libjemalloc.so"))))
         (add-after 'unpack 'install-web-dist
           (lambda* (#:key native-inputs inputs #:allow-other-keys)
             ;; Prebuilt frontend for RustEmbed in the server crate
             (mkdir-p "web")
             (copy-recursively
              (assoc-ref (or native-inputs inputs) "bichon-web-dist")
              "web/dist")))
         ;; Place the git-fetched outlook-pst under ./vendored-git/ so member
         ;; crates can reference it via path.  Its crates/pst is extracted as
         ;; a standalone package — cargo walks up to bichon's workspace, not
         ;; outlook-pst's, so `.workspace = true` inheritances can't resolve.
         (add-after 'unpack-rust-crates 'vendor-git-deps
           (lambda* (#:key inputs #:allow-other-keys)
             (mkdir-p "vendored-git")
             (define (handle-input pair)
               (let ((name (car pair))
                     (path (cdr pair)))
                 (cond
                  ((and (string? path)
                        (string-prefix? "rust-outlook-pst-" name))
                   (let ((dest "vendored-git/outlook-pst"))
                     (unless (file-exists? dest)
                       (copy-recursively (string-append path "/crates/pst")
                                         dest))
                     (chmod (string-append dest "/Cargo.toml") #o644)
                     (call-with-output-file (string-append dest "/Cargo.toml")
                       (lambda (port)
                         (display "\
[package]
name = \"outlook-pst\"
description = \"Outlook PST Store Provider in Rust\"
version = \"1.1.0\"
authors = [\"Microsoft\"]
edition = \"2021\"
rust-version = \"1.82\"
repository = \"https://github.com/microsoft/outlook-pst-rs\"
license = \"MIT\"
keywords = [\"win32\", \"outlook\", \"mapi\"]
categories = [\"os::windows-apis\"]

[dependencies]
byteorder = \"1\"
thiserror = \"2\"
tracing = \"0.1\"
" port))))))))
             (for-each handle-input inputs))))))
    (native-inputs
     `(("pkg-config" ,pkg-config)
       ("bichon-web-dist" ,bichon-web-dist)))
    (inputs
     (cons* jemalloc openssl `(,zstd "lib") (px-cargo-inputs 'bichon)))
    (home-page "https://github.com/rustmailer/bichon")
    (synopsis "Email archiver with full-text search and web interface")
    (description
     "Bichon is a lightweight email archiver that synchronizes emails from IMAP
servers, indexes them for full-text search, and provides a REST API and web
interface.  It supports multiple accounts, tag-based organization, and email
export in EML format.")
    (license license:agpl3)))

(define-public claws-mail-theme-breeze
  (package
    (name "claws-mail-theme-breeze")
    (version "0.0.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://www.claws-mail.org/download.php?file=themes/png/claws-mail-theme_breeze.tar.gz"))
       (sha256
        (base32 "104ak4m3s7i4d44clpn4kcq4bhjz92ybmpiw83dpg2xwc9w8k2pf"))))
    (build-system trivial-build-system)
    (arguments
     `(#:modules ((guix build utils))
       #:builder (begin
                   (use-modules (guix build utils)
                                (srfi srfi-26))
                   (let* ((source (assoc-ref %build-inputs "source"))
                          (tar (assoc-ref %build-inputs "tar"))
                          (gzip (assoc-ref %build-inputs "gzip"))
                          (theme-dir (string-append %output
                                      "/share/claws-mail/themes")))
                     (mkdir-p theme-dir)
                     (setenv "PATH"
                             (string-append gzip "/bin"))
                     (invoke (string-append tar "/bin/tar") "xvf" source "-C"
                             theme-dir)))))
    (native-inputs `(("tar" ,tar)
                     ("gzip" ,gzip)))
    (synopsis "claws-mail breeze theme")
    (home-page "https://www.claws-mail.org/themes.php")
    (description "claws-mail breeze theme")
    (license license:gpl3+)))