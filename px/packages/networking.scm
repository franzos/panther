;;; Package Repository for GNU Guix
;;; Copyright © 2021-2025 Franz Geffke <mail@gofranz.com>
;;; Copyright © 2023 Giacomo Leidi <therewasa@fishinthecalculator.me>
;;; Copyright © 2025 Benjamin Slade <slade@lambda-y.net>

(define-module (px packages networking)
  #:use-module (nonguix build-system binary)
  #:use-module (nonguix build-system chromium-binary)
  #:use-module (nonguix licenses)
  #:use-module ((guix licenses)
                :prefix license:)
  #:use-module (guix build-system cargo)
  #:use-module (guix build-system go)
  #:use-module (guix build-system linux-module)
  #:use-module (guix build-system pyproject)
  #:use-module (guix download)
  #:use-module (guix git-download)
  #:use-module (guix packages)
  #:use-module (guix gexp)
  #:use-module (guix utils)
  #:use-module (gnu packages golang)
  #:use-module (gnu packages golang-build)
  #:use-module (gnu packages golang-check)
  #:use-module (gnu packages golang-crypto)
  #:use-module (gnu packages golang-web)
  #:use-module (gnu packages golang-xyz)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages base)
  #:use-module (gnu packages gawk)
  #:use-module (gnu packages dns)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages build-tools)
  #:use-module (gnu packages check)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages curl)
  #:use-module (gnu packages fontutils)
  #:use-module (gnu packages freedesktop)
  #:use-module (gnu packages gettext)
  #:use-module (gnu packages gl)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages jemalloc)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages llvm)
  #:use-module (gnu packages xdisorg)
  #:use-module (gnu packages networking)
  #:use-module (gnu packages nss)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages python)
  #:use-module (gnu packages python-build)
  #:use-module (gnu packages python-compression)
  #:use-module (gnu packages python-crypto)
  #:use-module (gnu packages python-web)
  #:use-module (gnu packages python-xyz)
  #:use-module (gnu packages rust)
  #:use-module (gnu packages serialization)
  #:use-module (gnu packages sqlite)
  #:use-module (gnu packages vpn)
  #:use-module (gnu packages web)
  #:use-module (gnu packages xml)
  #:use-module (px packages go)
  #:use-module (px packages golang-xyz)
  #:use-module (px self)
  #:use-module (ice-9 match))

(define (dnclient-arch)
  (match (or (%current-system) (%current-target-system))
    ("x86_64-linux" "amd64")
    ("aarch64-linux" "arm64")))

(define-public dnclient
  (package
    (name "dnclient")
    (version "1.1.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://dl.defined.net/stable/binaries/dnclient/v" version
             "/linux/" (dnclient-arch) "/dnclient"))
       (file-name (string-append name "-" version "-" (dnclient-arch)))
       (sha256
        (base32
         (match (dnclient-arch)
           ("amd64" "0y58dfps1hk0016j5vi1qcdil6fxdn0kq89yxxa2id5396p1rd0s")
           ("arm64" "07cfi201na6njlcyh3ws6li8f23nf1lkbw6fzda4pl0pcfak2j3k"))))))
    (build-system binary-build-system)
    (arguments
     (list
      ;; Statically linked Go binary: nothing to patch, and stripping breaks
      ;; the Go build info the client reports to the control plane.
      #:strip-binaries? #f
      #:patchelf-plan #~'()
      #:install-plan #~'(("dnclient" "bin/"))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda* (#:key inputs #:allow-other-keys)
              (copy-file (assoc-ref inputs "source") "dnclient")
              (chmod "dnclient" #o755))))))
    (supported-systems '("x86_64-linux" "aarch64-linux"))
    (home-page "https://www.defined.net")
    (synopsis "Managed Nebula client from Defined Networking")
    (description
     "@command{dnclient} is the host agent for Defined Networking's managed
Nebula service.  It enrolls a host into a managed network, fetches and renews
its certificates from the control plane, and runs the embedded Nebula client.

The @code{install}, @code{start} and @code{stop} sub-commands only know about
systemd, OpenRC, upstart and launchd, so they do nothing useful here; use
@code{dnclient-service-type} from @code{(px services networking)} to run the
daemon under the Shepherd.  Enrollment stays a manual step:
@command{dnclient enroll -code CODE}.")
    (license (nonfree "https://www.defined.net/terms/"))))

(define-public nebula
  (package
    (name "nebula")
    (version "1.12.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/slackhq/nebula/releases/download/v" version
             "/nebula-linux-amd64.tar.gz"))
       (sha256
        (base32 "0lgysfvs0a0d3ydggb2y71f7a9dqwgwwbs29ra8m6zngcpjnmgs4"))))
    (build-system binary-build-system)
    (arguments
     `(#:phases (modify-phases %standard-phases
                  (add-after 'unpack 'adjust-paths
                    (lambda* (#:key outputs #:allow-other-keys)
                      (let ((bin (string-append (assoc-ref outputs "out")
                                                "/bin")))
                        (mkdir-p bin)
                        (install-file "nebula" bin)
                        (install-file "nebula-cert" bin)))))))
    (inputs `(("expat" ,expat)))
    (supported-systems '("x86_64-linux"))
    (home-page "https://github.com/slackhq/nebula")
    (synopsis
     "A scalable overlay networking tool with a focus on performance, simplicity and security")
    (description
     "Nebula is a scalable overlay networking tool with a focus on performance, simplicity
and security.It lets you seamlessly connect computers anywhere in the world. Nebula is portable,
and runs on Linux, OSX, Windows, iOS, and Android. It can be used to connect a small number of computers,
but is also able to connect tens of thousands of computers.")
    (license license:expat)))

(define-public ngrok
  (package
    (name "ngrok")
    (version "3.39.17")
    (source
     ;; The equinox.io download serves whatever release is current, ignoring
     ;; the version in the path, so its hash changes without the version
     ;; changing.  The APT pool keeps every release at an immutable URL.
     (origin
       (method url-fetch)
       (uri (string-append
             "https://ngrok-agent.s3.amazonaws.com/pool/main/n/ngrok/ngrok_"
             version "-0_"
             (match (or (%current-system) (%current-target-system))
               ("x86_64-linux" "amd64")
               ("aarch64-linux" "arm64"))
             ".deb"))
       (file-name (string-append name "-" version "-"
                                 (match (or (%current-system)
                                            (%current-target-system))
                                   ("x86_64-linux" "amd64")
                                   ("aarch64-linux" "arm64"))
                                 ".deb"))
       (sha256
        (base32
         (match (or (%current-system) (%current-target-system))
           ("x86_64-linux"
            "08q68vg1fz9iygf66fc8zyyw9a72avvs03qhyjb795v4iz619hs2")
           ("aarch64-linux"
            "0hac7l07bmd4jf4yn2apvp4jnhdpkywxyplydffl8h7y1jnhdwfy"))))))
    (build-system binary-build-system)
    (arguments
     (list
      #:strip-binaries? #f
      #:patchelf-plan #~'()
      #:install-plan #~'(("usr/local/bin/ngrok" "bin/ngrok"))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda* (#:key inputs #:allow-other-keys)
              (invoke "ar" "x" (assoc-ref inputs "source"))
              (invoke "tar" "xf" "data.tar.xz")
              (for-each delete-file
                        '("control.tar.xz" "data.tar.xz" "debian-binary")))))))
    (supported-systems '("x86_64-linux" "aarch64-linux"))
    (home-page "https://ngrok.com")
    (synopsis "Secure tunnels to localhost")
    (description
     "ngrok exposes local networked services behind NATs and firewalls to
the public internet over a secure tunnel.  It is useful for sharing local
websites, building and testing webhook consumers, and self-hosting personal
services.  This package ships the official statically-linked binary from
ngrok.")
    (license (nonfree "https://ngrok.com/tos"))))

(define-public v2ray
  (package
    (name "v2ray")
    (version "5.53.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/v2fly/v2ray-core/releases/download/v" version
             "/v2ray-linux-64.zip"))
       (sha256
        (base32 "1yml675lgi0m83cn3rin8k5dml1s5f27qjwvb490nzd5cpp8mfvb"))))
    (build-system binary-build-system)
    (arguments
     `(#:install-plan '(("v2ray" "/bin/")
                        ("geoip.dat" "/bin/")
                        ("geosite.dat" "/bin/")
                        ("config.json" "/bin/"))
       #:phases (modify-phases %standard-phases
                  (replace 'unpack
                    (lambda* (#:key source #:allow-other-keys)
                      (invoke "unzip" source))))))
    (native-inputs (list unzip))
    (supported-systems '("x86_64-linux"))
    (home-page "https://tricks.aseman.io")
    (synopsis
     " A platform for building proxies to bypass network restrictions.")
    (description
     "Project V is a set of network tools that help you to build your
own computer network. It secures your network connections and thus protects your
privacy. See our website for more information.")
    (license license:expat)))

(define-public xray-core
  (package
    (name "xray-core")
    (version "26.12.22")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/XTLS/Xray-core/releases/download/v" version
             "/Xray-linux-64.zip"))
       (file-name (string-append "Xray-linux-64-" version ".zip"))
       (sha256
        (base32 "0knksywhqyxkli3p8z11sjzx6r8ymqcf23m0q4bv2l49xvmcbnbh"))))
    (build-system binary-build-system)
    (arguments
     `(#:install-plan '(("xray" "/bin/")
                        ("geoip.dat" "/bin/")
                        ("geosite.dat" "/bin/"))
       #:phases (modify-phases %standard-phases
                  (replace 'unpack
                    (lambda* (#:key source #:allow-other-keys)
                      (invoke "unzip" source))))))
    (native-inputs (list unzip))
    (supported-systems '("x86_64-linux"))
    (home-page "https://tricks.aseman.io")
    (synopsis
     " A platform for building proxies to bypass network restrictions.")
    (description
     "Project V is a set of network tools that help you to build your
own computer network. It secures your network connections and thus protects your
privacy. See our website for more information.")
    (license license:mpl2.0)))

;;
;; Tailscale
;;
;; Derived from guix-tailscale by Brennan Vincent
;; https://github.com/umanwizard/guix-tailscale
;; Licensed under the Apache License, Version 2.0

(define-public tailscale
  (let ((version "1.104.5"))
    (package
      (name "tailscale")
      (version version)
      (source (origin
                (method go-fetch-vendored)
                (uri (go-git-reference
                      (url "https://github.com/tailscale/tailscale")
                      (commit "v1.104.5")
                      (go go-1.27)
                      (sha (base32 "0wwr54km7hri7aa67rickjqlp47yv8h93ds61i2x9h7rxq2jkbka"))))
                (sha256
                 (base32
                  "19w2fnygfx171wlyccg18z1dfqgmzm6sb0h6x3dwyzd1n8vi7z9j"))))
      (build-system go-build-system)
      (arguments
       `(#:import-path "tailscale.com/cmd/tailscale"
         #:unpack-path "tailscale.com"
         #:install-source? #f
         #:phases
         (modify-phases %standard-phases
           (delete 'check))
         #:go ,go-1.27))
      (home-page "https://tailscale.com")
      (synopsis "Tailscale VPN client")
      (description "Tailscale is a zero-config VPN based on WireGuard.
This package provides the Tailscale client command-line interface.")
      (license license:bsd-3))))

(define-public tailscaled
  (let ((import-path "tailscale.com/cmd/tailscaled"))
    (package
      (inherit tailscale)
      (name "tailscaled")
      (arguments
       (substitute-keyword-arguments (package-arguments tailscale)
         ((#:import-path _ #f)
          import-path)
         ((#:phases phases #~%standard-phases)
          #~(modify-phases #$phases
              (replace 'build
                (lambda _
                  (unsetenv "GO111MODULE")
                  (chdir "./src/tailscale.com")
                  (invoke "go" "build" "-o" "tailscaled"
                          #$import-path)
                  (chdir "../..")))
              (replace 'install
                (lambda _
                  (install-file "src/tailscale.com/tailscaled"
                                (string-append #$output "/bin"))))))))
      (synopsis "Tailscale VPN daemon")
      (description "Tailscale is a zero-config VPN based on WireGuard.
This package provides the Tailscale daemon (tailscaled) which manages
the VPN connection."))))

(define-public ivpn
  (package
    (name "ivpn")
    (version "3.16.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/ivpn/desktop-app")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1algk0n668rck0h9vhm5kc3n64v5xfrwa4x8nalhikhdv03vif5i"))))
    (build-system go-build-system)
    (arguments
     (list
      #:go go-1.26
      #:import-path "github.com/ivpn/desktop-app/daemon"
      #:unpack-path "github.com/ivpn/desktop-app"
      #:install-source? #f
      #:tests? #f  ; Tests require external binaries and network
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'patch-paths
            (lambda* (#:key inputs #:allow-other-keys)
              (with-directory-excursion "src/github.com/ivpn/desktop-app/daemon"
                (substitute* "service/platform/platform_linux_release.go"
                  (("installDir := \"/opt/ivpn\"")
                   (string-append "installDir := \"" #$output "/share/ivpn\""))
                  (("path\\.Join\\(installDir, \"obfsproxy/obfs4proxy\"\\)")
                   (format #f "~s" (search-input-file inputs "bin/lyrebird")))
                  (("path\\.Join\\(installDir, \"wireguard-tools/(wg|wg-quick)\"\\)"
                    _ program)
                   (format #f "~s" (search-input-file
                                    inputs (string-append "bin/" program))))
                  (("path\\.Join\\(installDir, \"dnscrypt-proxy/dnscrypt-proxy\"\\)")
                   (format #f "~s" (search-input-file inputs
                                                      "bin/dnscrypt-proxy"))))
                ;; Only packaged for x86_64; the daemon runs without it.
                (when (assoc-ref inputs "v2ray")
                  (substitute* "service/platform/platform_linux_release.go"
                    (("path\\.Join\\(installDir, \"v2ray/v2ray\"\\)")
                     (format #f "~s" (search-input-file inputs "bin/v2ray")))))
                ;; OpenVPN runs these without PATH.
                (substitute* '("References/Linux/etc/client.up"
                               "References/Linux/etc/client.down")
                  (("^( *)(mv|chmod|rm|cp) " _ indentation program)
                   (string-append indentation
                                  (search-input-file
                                   inputs (string-append "bin/" program))
                                  " ")))
                (substitute* "service/platform/platform_linux.go"
                  (("\"/usr/sbin/openvpn\"")
                   (format #f "~s" (search-input-file inputs "sbin/openvpn")))
                  (("/sbin/ip route")
                   (string-append (search-input-file inputs "sbin/ip")
                                  " route"))
                  ;; The daemon only accepts its copy of the server list with
                  ;; these permissions; the bundled one is 0444 here.
                  (("srcStat, err := os\\.Stat") "_, err := os.Stat")
                  (("srcStat\\.Mode\\(\\)") "0600"))
                (substitute* "netinfo/netinfo_linux.go"
                  (("\"/sbin/ip\"")
                   (format #f "~s" (search-input-file inputs "sbin/ip"))))
                ;; Files in the store are read-only and may belong to the
                ;; build daemon's user, where this wants root and 0400.
                (substitute* "service/platform/filerights/frigths_unix.go"
                  (("// check is file exists")
                   (string-append "if strings.HasPrefix(file, \""
                                  (%store-directory) "/\") {
    _, err := getFileStat(file)
    return err
  }
  // check is file exists"))))))
          (replace 'build
            (lambda* (#:key import-path build-flags #:allow-other-keys)
              (let ((ldflags (string-append
                              "-s -w"
                              " -X github.com/ivpn/desktop-app/daemon/version._version="
                              #$version)))
                ;; Build the daemon
                (apply invoke "go" "build" "-v" "-x"
                       (string-append "-ldflags=" ldflags)
                       "-o" "bin/ivpn-service"
                       import-path
                       build-flags)
                ;; Build the CLI
                (apply invoke "go" "build" "-v" "-x"
                       (string-append "-ldflags=" ldflags)
                       "-o" "bin/ivpn"
                       "github.com/ivpn/desktop-app/cli"
                       build-flags))))
          (replace 'install
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (bin (string-append out "/bin"))
                     (sbin (string-append out "/sbin"))
                     (etc (string-append out "/share/ivpn/etc"))
                     (references (string-append "src/github.com/ivpn/"
                                                "desktop-app/daemon/References")))
                (mkdir-p bin)
                (mkdir-p sbin)
                (install-file "bin/ivpn-service" sbin)
                (install-file "bin/ivpn" bin)
                (for-each (lambda (directory)
                            (copy-recursively
                             (string-append references "/" directory "/etc")
                             etc))
                          '("common" "Linux"))
                (for-each (lambda (script)
                            (chmod (string-append etc "/" script) #o555))
                          '("client.up" "client.down" "firewall.sh"
                            "splittun.sh"))
                ;; For the scripts and for wg-quick.
                (wrap-program (string-append sbin "/ivpn-service")
                  `("PATH" ":" prefix
                    ,(map (lambda (program)
                            (dirname (search-input-file inputs program)))
                          '("bin/bash" "bin/cat" "bin/awk" "bin/grep"
                            "bin/sed" "bin/ps" "sbin/ip" "sbin/iptables"))))))))))
    (inputs
     (append (list bash-minimal
                   coreutils
                   dnscrypt-proxy
                   gawk
                   grep
                   iproute
                   iptables
                   lyrebird
                   openvpn
                   procps
                   sed
                   wireguard-tools)
             (if (target-x86-64?)
                 (list v2ray)
                 '())))
    (native-inputs
     (list go-github-com-fsnotify-fsnotify
           go-github-com-google-uuid
           go-github-com-shirou-gopsutil-v4
           go-github-com-stretchr-testify
           go-golang-org-x-crypto
           go-golang-org-x-net
           go-golang-org-x-sync
           go-golang-org-x-sys
           go-golang-zx2c4-com-wireguard
           go-golang-zx2c4-com-wireguard-wgctrl
           go-github-com-mdlayher-wifi-next
           go-github-com-mdlayher-netlink
           go-github-com-mdlayher-genetlink
           go-github-com-mdlayher-socket
           go-github-com-josharian-native
           go-github-com-olekukonko-tablewriter))
    (home-page "https://www.ivpn.net/")
    (synopsis "IVPN client daemon and CLI")
    (description
     "IVPN is a privacy-focused VPN service.  This package provides the daemon
service and command-line interface for connecting to IVPN servers using
OpenVPN or WireGuard protocols.  Features include kill-switch, multi-hop
connections, and custom DNS settings.  The post-quantum key exchange for
WireGuard isn't included.")
    (license license:gpl3+)))

(define-public vpnmux
  (package
    (name "vpnmux")
    (version "0.1.3")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/franzos/vpnmux")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "13yhppz3b76ra60wimivf8c5w1jbcm11rmsjwqbxsjmrjwj6hlj5"))))
    (build-system cargo-build-system)
    (arguments
     `(#:install-source? #f))
    (home-page "https://github.com/franzos/vpnmux")
    (synopsis "Arbitrate Mullvad and Tailscale at the netfilter/DNS layer")
    (description
     "vpnmux is a control-loop daemon and CLI that keeps Mullvad VPN and
Tailscale from conflicting at the netfilter and DNS layers.  It continuously
reconciles the system to a desired provider state (@code{none}, @code{mullvad},
@code{tailscale}, or both) by driving the @command{nft}, @command{mullvad}, and
@command{tailscale} binaries, handling DNS automatically.")
    (license license:gpl3)))

(define-public oha
  (package
    (name "oha")
    (version "1.17.0")
    (source
     (origin
       (method url-fetch)
       (uri (crate-uri "oha" version))
       (file-name (string-append name "-" version ".tar.gz"))
       (sha256
        (base32 "1a1avipxf0k0z13ghhak50i9sgzdwk7w0yp9rf7bk4iqphybad0q"))))
    (build-system cargo-build-system)
    (arguments
     `(#:install-source? #f
       #:tests? #f
       #:rust ,rust-1.95
       #:phases
       (modify-phases %standard-phases
         (add-after 'unpack 'override-jemalloc
           (lambda* (#:key inputs #:allow-other-keys)
             (let ((jemalloc (assoc-ref inputs "jemalloc")))
               (setenv "CARGO_FEATURE_UNPREFIXED_MALLOC_ON_SUPPORTED_PLATFORMS" "1")
               (setenv "JEMALLOC_OVERRIDE"
                       (string-append jemalloc "/lib/libjemalloc.so"))))))))
    (native-inputs (list pkg-config))
    (inputs
     (cons* jemalloc
            sqlite
            (px-cargo-inputs 'oha)))
    (home-page "https://github.com/hatoo/oha")
    (synopsis "HTTP load generator with real-time TUI")
    (description
     "Oha is an HTTP load generator inspired by rakyll/hey, written in Rust.
It sends configurable load to web applications and displays real-time
statistics in a terminal user interface powered by ratatui.")
    (license license:expat)))

(define-public sniffnet
  (package
    (name "sniffnet")
    (version "1.6.0")
    (source
     (origin
       (method url-fetch)
       (uri (crate-uri "sniffnet" version))
       (file-name (string-append name "-" version ".tar.gz"))
       (sha256
        (base32 "0dl8j77spiw94lbmxima76n41gv0y1iyms04b2r5ydpz7bjd5c1v"))))
    (build-system cargo-build-system)
    (arguments
     `(#:install-source? #f
       #:tests? #f
       #:rust ,rust-1.98
       #:phases
       (modify-phases %standard-phases
         (add-after 'install 'wrap-program
           (lambda* (#:key inputs outputs #:allow-other-keys)
             (let ((out (assoc-ref outputs "out"))
                   (mesa (assoc-ref inputs "mesa"))
                   (wayland (assoc-ref inputs "wayland"))
                   (libxkbcommon (assoc-ref inputs "libxkbcommon")))
               (wrap-program (string-append out "/bin/sniffnet")
                 `("LD_LIBRARY_PATH" ":" prefix
                   (,(string-append mesa "/lib")
                    ,(string-append wayland "/lib")
                    ,(string-append libxkbcommon "/lib"))))))))))
    (native-inputs (list pkg-config))
    (inputs
     (cons* alsa-lib
            fontconfig
            libpcap
            libxkbcommon
            mesa
            wayland
            (px-cargo-inputs 'sniffnet)))
    (home-page "https://sniffnet.net")
    (synopsis "Application to comfortably monitor your network traffic")
    (description
     "Sniffnet is a cross-platform GUI application to monitor your network
traffic. It provides real-time visualization of network connections, traffic
statistics, and allows filtering by protocol, IP address, and port. Features
include geolocation of remote hosts, custom notifications, and export of
captured data.")
    (license (list license:expat license:asl2.0))))

(define-public halloy
  (package
    (name "halloy")
    (version "2026.10.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/squidowl/halloy/archive/refs/tags/"
             version ".tar.gz"))
       (file-name (string-append name "-" version ".tar.gz"))
       (sha256
        (base32 "15wak88hqm4fkgf2lgcmk78cd5d7i2qqyhj3gnhgg47j9mx4rhvf"))))
    (build-system cargo-build-system)
    (arguments
     (list
      #:install-source? #f
      #:tests? #f
      #:rust rust-1.95
      ;; cargo metadata lists the data library first, hiding the binary.
      #:cargo-install-paths ''(".")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'configure 'patch-git-deps-to-paths
            (lambda _
              (define (find-vendor-dir pattern)
                (let ((dirs (find-files "guix-vendor" pattern
                                        #:directories? #t
                                        #:fail-on-error? #f)))
                  (if (pair? dirs) (car dirs) #f)))
              (let ((iced-dir (find-vendor-dir "^rust-iced-0\\.15"))
                    (cryoglyph-dir (find-vendor-dir "^rust-cryoglyph-0\\.1\\.0\\.b457678"))
                    (cosmic-text-dir (find-vendor-dir "^rust-cosmic-text-0\\.19\\.0\\.f959ab5"))
                    (winit-dir (find-vendor-dir "^rust-winit-0\\.30.*05b8ff")))
                ;; Patch halloy's [patch.crates-io] git refs to local paths
                (substitute* "Cargo.toml"
                  (("iced = \\{ git = [^}]+\\}")
                   (string-append "iced = { path = \"" iced-dir "\" }"))
                  (("iced_core = \\{ git = [^}]+\\}")
                   (string-append "iced_core = { path = \"" iced-dir "/core\" }"))
                  (("iced_wgpu = \\{ git = [^}]+\\}")
                   (string-append "iced_wgpu = { path = \"" iced-dir "/wgpu\" }"))
                  ;; iced's cosmic-text is replaced by path below
                  (("^\\[patch\\.\"https://github.com/hecrj/cosmic-text.git\"\\]\n") "")
                  (("^cosmic-text = \\{ git = [^}]+\\}\n") ""))
                ;; Patch iced workspace's own git deps (cosmic-text, cryoglyph, winit)
                (let ((iced-cargo (string-append iced-dir "/Cargo.toml")))
                  (when (file-exists? iced-cargo)
                    (substitute* iced-cargo
                      (("cosmic-text = \\{ git = [^}]+\\}")
                       (string-append "cosmic-text = { path = \"../../"
                                      cosmic-text-dir "\" }"))
                      (("cryoglyph = \\{ git = [^}]+\\}")
                       (string-append "cryoglyph = { path = \"../../"
                                      cryoglyph-dir "\" }"))
                      (("winit = \\{ git = [^}]+\\}")
                       (string-append "winit = { path = \"../../"
                                      winit-dir "\" }")))))
                (substitute* (string-append cryoglyph-dir "/Cargo.toml")
                  (("cosmic-text = \\{ git = [^}]+\\}")
                   (string-append "cosmic-text = { path = \"../../"
                                  cosmic-text-dir "\" }")))
                (when (file-exists? "Cargo.lock")
                  (delete-file "Cargo.lock")))))
          (add-after 'install 'wrap-program
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let ((out (assoc-ref outputs "out"))
                    (mesa (assoc-ref inputs "mesa"))
                    (wayland (assoc-ref inputs "wayland"))
                    (libxkbcommon (assoc-ref inputs "libxkbcommon")))
                (wrap-program (string-append out "/bin/halloy")
                  `("LD_LIBRARY_PATH" ":" prefix
                    (,(string-append mesa "/lib")
                     ,(string-append wayland "/lib")
                     ,(string-append libxkbcommon "/lib"))))))))))
    (native-inputs (list pkg-config))
    (inputs
     (cons* alsa-lib
            fontconfig
            libxkbcommon
            mesa
            openssl
            sqlite
            wayland
            (px-cargo-inputs 'halloy)))
    (home-page "https://halloy.chat")
    (synopsis "IRC client written in Rust")
    (description
     "Halloy is an open-source IRC client written in Rust with the Iced GUI
framework.  It supports IRCv3 features including SASL authentication, DCC
transfers, auto-completion, desktop notifications, and custom themes.")
    (license license:gpl3+)))

(define-public hatsu
  (package
    (name "hatsu")
    (version "0.3.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/importantimport/hatsu")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1zsmjbw3g7nxl859f88bki8wnhd56dxvl447w5a143fd96rf4hgr"))))
    (build-system cargo-build-system)
    (arguments
     `(#:install-source? #f
       #:rust ,rust-1.95
       #:tests? #f))
    (native-inputs (list pkg-config))
    (inputs
     (cons* openssl
            sqlite
            (px-cargo-inputs 'hatsu)))
    (home-page "https://github.com/importantimport/hatsu")
    (synopsis "Self-hosted bridge for static sites to the Fediverse")
    (description
     "Hatsu is a self-hosted bridge that brings static websites into the
Fediverse via ActivityPub.  It handles user discovery, content federation,
follow management, and backfeeding of replies from Fediverse users to your
static site.")
    (license license:agpl3+)))

(define %mullvad-vpn-desktop-version "2026.5")

(define (mullvad-vpn-desktop-origin-url system)
  (string-append "https://github.com/mullvad/mullvadvpn-app/releases/"
                 "download/" %mullvad-vpn-desktop-version "/MullvadVPN-"
                 %mullvad-vpn-desktop-version "_" system "64.deb"))

(define* (mullvad-vpn-desktop-origin-values #:key amd64-hash aarch64-hash)
  (match (%current-system)
    ("x86_64-linux"
     (values (mullvad-vpn-desktop-origin-url "amd") amd64-hash))
    ("aarch64-linux"
     (values (mullvad-vpn-desktop-origin-url "arm") aarch64-hash))))

(define-public mullvad-vpn-desktop
  (define-values (url hash)
    (mullvad-vpn-desktop-origin-values
     #:amd64-hash "1az751s2wmalff8axc019xf2k70yp4mz18lc1vsrg1aqa82d0sxa"
     #:aarch64-hash "0h4r6zrfc2sw2cka85678yawjp8gnkk5i0dz8mz07lgc0gr7ha76"))
  (package
    (name "mullvad-vpn-desktop")
    (version %mullvad-vpn-desktop-version)
    (source
     (origin
       (method url-fetch)
       (uri url)
       (file-name (string-append name "-" version "-" (%current-system) ".deb"))
       (sha256 (base32 hash))))
    (build-system chromium-binary-build-system)
    (arguments
     (list
       ;; There's no point in substitutes.
       #:substitutable? #f
       #:validate-runpath? #f ; TODO: fails on wrapped binary and included other files
       #:wrapper-plan
        #~(append
           (list "usr/bin/mullvad"
                 "usr/bin/mullvad-daemon"
                 "usr/bin/mullvad-exclude")
           (map (lambda (file)
                  (string-append "opt/Mullvad VPN/" file))
                '("chrome-sandbox"
                  "chrome_crashpad_handler"
                  "libEGL.so"
                  "libffmpeg.so"
                  "libGLESv2.so"
                  "libvk_swiftshader.so"
                  "libvulkan.so.1"
                  "mullvad-gui"
                  "resources/mullvad-problem-report"
                  "resources/mullvad-setup")))
       #:install-plan
        #~'(("opt/" "/share")
            ("usr/bin/" "/bin")
            ("usr/lib/" "/lib")
            ("usr/local/share/" "/share")
            ("usr/share/" "/share"))
       #:phases
        #~(modify-phases %standard-phases
            (replace 'binary-unpack
              (lambda* (#:key inputs #:allow-other-keys)
                 (invoke "ar" "x" #$source)
                 ;; _gpgbuilder is absent from newer debs.
                 (invoke "rm" "-vf" "control.tar.xz"
                                   "debian-binary"
                                   "_gpgbuilder"
                                   (string-append #$name "-" #$version "-" #$(%current-system) ".deb"))
                 (invoke "tar" "xvf" "data.tar.xz")
                 (invoke "rm" "-vrf" "data.tar.xz" "./usr/bin/mullvad-problem-report")))
            (add-before 'install 'patch-assets
              (lambda _
                 (let* ((bin (string-append #$output "/bin"))
                        (icon (string-append #$output "/share/icons/hicolor/1024x1024/apps/mullvad-vpn.png"))
                        (usr/share "./usr/share")
                        (old-exe "/opt/Mullvad VPN/mullvad-vpn")
                        (exe (string-append bin "/mullvad-vpn")))
                   (patch-shebang (string-append (getcwd) old-exe))
                   (substitute* (string-append usr/share "/applications/mullvad-vpn.desktop")
                    (("^Icon=mullvad-vpn") (string-append "Icon=" icon))
                    (((string-append "^Exec=\"" old-exe "\"")) (string-append "Exec=" exe))))))
            (add-before 'install-wrapper 'symlink-entrypoint
             (lambda _
               (let* ((bin (string-append #$output "/bin"))
                      (exe (string-append bin "/mullvad-vpn"))
                      (daemon-exe (string-append bin "/mullvad-daemon"))
                      (share (string-append #$output "/share/Mullvad VPN"))
                      (share/resources (string-append share "/resources"))
                      (target (string-append share "/mullvad-vpn")))
                 (symlink (string-append share "/resources/mullvad-problem-report")
                          (string-append bin "/mullvad-problem-report"))
                 (symlink target exe)
                 (wrap-program exe
                   `("MULLVAD_DISABLE_UPDATE_NOTIFICATION" = ("1"))
                   `("LD_LIBRARY_PATH" = (,share)))
                 (wrap-program daemon-exe
                   `("MULLVAD_RESOURCE_DIR" = (,share/resources)))))))))
    (native-inputs (list tar))
    (inputs
     (list iputils
           libnotify))
    (synopsis "The Mullvad VPN client app for desktop")
    (supported-systems '("x86_64-linux" "aarch64-linux"))
    (description "This is the VPN client software for the Mullvad VPN service.
For more information about the service, please visit Mullvad's website,
mullvad.net (Also accessible via Tor on this onion service).")
    (home-page "https://mullvad.net")
    (license license:gpl3)))

(define-public python-kaitaistruct
  (package
    (name "python-kaitaistruct")
    (version "0.11")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "kaitaistruct" version))
       (sha256
        (base32 "0jyp4lv4a18qgd12mn5qg7awp2i66fbqwx6g7bjvhy4f51jffgh5"))))
    (build-system pyproject-build-system)
    (arguments
     (list #:tests? #f))                ;no tests in the sdist
    (native-inputs (list python-setuptools))
    (home-page "https://kaitai.io")
    (synopsis "Kaitai Struct runtime library for Python")
    (description
     "This package provides the Python runtime library for parsers generated
by the Kaitai Struct compiler, a declarative binary format parsing language.")
    (license license:expat)))

;; mitmproxy's HTTP/3 layer relies on aioquic 1.2 internals.
(define-public python-aioquic-1.2
  (package
    (inherit python-aioquic)
    (version "1.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/aiortc/aioquic")
             (commit version)))
       (file-name (git-file-name "python-aioquic" version))
       (sha256
        (base32 "12zj7wn64dhpdy8dj17gy9h5kwpbxni4pnhp0ddfpliikvz08228"))))))

(define-public python-mitmproxy-rs
  (package
    (name "python-mitmproxy-rs")
    (version "0.12.15")
    (source
     (origin
       (method url-fetch)
       (uri (pypi-uri "mitmproxy_rs" version))
       (sha256
        (base32 "09w3x0w7kgllr9hhnpx2b76x05na5dxjq3h6m24m58jb78ky7rzi"))
       (modules '((guix build utils)))
       (snippet
        ;; mitmproxy_linux provides the eBPF redirector for local capture
        ;; mode, which needs a nightly toolchain and bpf-linker.
        #~(begin
            (delete-file "benches/openvpnserv.exe")
            (substitute* "pyproject.toml"
              (("^ *\"mitmproxy_(windows|linux|macos)==.*\n") ""))
            (substitute* "mitmproxy-rs/src/lib.rs"
              (("m\\.py\\(\\)\\.import\\(\"mitmproxy_linux\"\\)\\?;")
               "{}"))))))
    (build-system cargo-build-system)
    (arguments
     (list
      #:rust rust-1.95
      #:install-source? #f
      #:tests? #f                       ;Rust tests need a Python runtime
      #:imported-modules `(,@%cargo-build-system-modules
                           ,@%pyproject-build-system-modules)
      #:modules '((guix build cargo-build-system)
                  ((guix build pyproject-build-system) #:prefix py:)
                  (guix build utils))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'build)
          (replace 'install
            (assoc-ref py:%standard-phases 'install))
          (add-before 'install 'build-python-module
            (assoc-ref py:%standard-phases 'build)))))
    (native-inputs (list maturin python-wrapper))
    (inputs (px-cargo-inputs 'python-mitmproxy-rs))
    (home-page "https://github.com/mitmproxy/mitmproxy_rs")
    (synopsis "Rust components of mitmproxy")
    (description
     "This package provides the Rust parts of mitmproxy as a Python extension
module: WireGuard and TUN interface modes, DNS resolution, certificate
handling, content views and syntax highlighting.  The Linux local capture
redirector is not included.")
    (license license:expat)))

(define-public mitmproxy
  (package
    (name "mitmproxy")
    (version "12.3.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/mitmproxy/mitmproxy")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0lsvp2d5a70vnwhhg23fjyp80ra4ikr8h7bsbhdbwxwwvj9hvpqx"))))
    (build-system pyproject-build-system)
    (arguments
     (list
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'relax-requirements
            (lambda _
              (substitute* "pyproject.toml"
                (("^( *\"[A-Za-z0-9_.-]+)[<>=][^\";]*" _ name)
                 name)
                ;; pytest 9 rejects [tool.pytest] next to ini_options.
                (("\\[tool\\.pytest\\.individual_coverage\\]")
                 "[tool.individual_coverage]"))))
          (add-before 'check 'set-home
            (lambda _
              (setenv "HOME" "/tmp"))))
      #:test-flags
      ;; Need system DNS, a TUN device or a prebuilt WireGuard client.
      #~(list "--deselect=test/mitmproxy/addons/test_dns_resolver.py::test_name_servers"
              "--deselect=test/mitmproxy/addons/test_proxyserver.py::test_dns"
              "--deselect=test/mitmproxy/proxy/test_mode_servers.py::test_tun_mode"
              "--deselect=test/mitmproxy/proxy/test_mode_servers.py::test_wireguard")))
    (native-inputs
     (list nss-certs-for-test
           python-hypothesis
           python-pytest
           python-pytest-asyncio
           python-pytest-timeout
           python-setuptools))
    (propagated-inputs
     (list python-aioquic-1.2
           python-argon2-cffi
           python-asgiref
           python-backports-zstd
           python-bcrypt
           python-brotli
           python-certifi
           python-cryptography
           python-flask
           python-h11
           python-h2
           python-hyperframe
           python-kaitaistruct
           python-ldap3
           python-mitmproxy-rs
           python-publicsuffix2
           python-pyopenssl
           python-pyparsing
           python-pyperclip
           python-ruamel.yaml
           python-sortedcontainers
           python-tornado
           python-urwid
           python-wsproto))
    (home-page "https://mitmproxy.org")
    (synopsis "Interactive TLS-capable intercepting HTTP proxy")
    (description
     "mitmproxy is an interactive, TLS-capable intercepting proxy for HTTP/1,
HTTP/2, HTTP/3 and WebSockets.  It provides a console interface
(@command{mitmproxy}), a command-line tool (@command{mitmdump}) and a web
interface (@command{mitmweb}).")
    (license license:expat)))

(define-public strongswan-6
  (package
    (inherit strongswan)
    (name "strongswan")
    (version "6.2.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://download.strongswan.org/strongswan-"
                           version ".tar.bz2"))
       (sha256
        (base32 "0722l3rlrwvg3g56a5knq6i52zv1w8v8gr8qy3jr6hjwkmxm4znn"))
       (snippet
        #~(begin
            (use-modules (guix build utils))
            (with-directory-excursion "src"
              (for-each delete-file
                        '("starter/parser/lexer.c"
                          "libstrongswan/settings/settings_lexer.c"
                          "starter/parser/parser.c"
                          "starter/parser/parser.h"
                          "libstrongswan/settings/settings_parser.c"
                          "libstrongswan/settings/settings_parser.h"
                          "libstrongswan/asn1/oid.c"
                          "libstrongswan/asn1/oid.h")))))))
    (arguments
     (substitute-keyword-arguments (package-arguments strongswan)
       ((#:configure-flags flags)
        ;; The blowfish, led and soup plugins no longer exist in 6.x.  Stroke
        ;; is off by default there, but strongswan-service-type runs the
        ;; ipsec starter it provides.
        `(cons "--enable-stroke"
               (filter (lambda (flag)
                         (not (member flag '("--disable-blowfish"
                                             "--enable-led"
                                             "--enable-soup"))))
                       ,flags)))))
    (inputs
     (modify-inputs (package-inputs strongswan)
       (delete "libsoup-minimal")
       (append sqlite)))))

;; IKEv1 is off by default since 6.1; FortiGate aggressive-mode/XAuth dial-up
;; tunnels still need it.
(define-public strongswan-ikev1
  (package
    (inherit strongswan-6)
    (name "strongswan-ikev1")
    (arguments
     (substitute-keyword-arguments (package-arguments strongswan-6)
       ((#:configure-flags flags)
        `(cons "--enable-ikev1" ,flags))))
    (synopsis "IPsec-based VPN tool, with IKEv1 support")))

(define-public net-tools
  (package
    (inherit (@ (gnu packages linux) net-tools))
    (version "2.10")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "mirror://sourceforge/net-tools/net-tools-"
                           version ".tar.xz"))
       (sha256
        (base32 "0s8db1pxkfccw0r3zfdplzvm4fbm6d8vvjn3a7x9ps21a9d46qmj"))))
    (native-inputs (list gettext-minimal))))

(define-public iw
  (package
    (inherit (@ (gnu packages linux) iw))
    (version "6.17")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "mirror://kernel.org/software/network/iw/iw-"
                           version ".tar.xz"))
       (sha256
        (base32 "0cqy1gjczf2mbgp5h0zm0xqkf5g4cbaq0rysayr3kaw9h94jw63x"))))))

(define-public opensnitch-daemon
  (let ((commit "c38916fed8466afeb56f82e13c7462095bb7e253")
        (revision "1")
        (base (@ (gnu packages networking) opensnitch-daemon)))
    (package
      (inherit base)
      (version (git-version "1.9.0" revision commit))
      (source
       (origin
         (method git-fetch)
         (uri (git-reference
               (url "https://github.com/franzos/opensnitch")
               (commit commit)))
         (file-name (git-file-name "opensnitch" version))
         (sha256
          (base32 "08yav1gl5aiw7zjzhdplx04gmmrvdz8ic1pcdmhrwp644mx9kl1k"))))
      (native-inputs
       (modify-inputs (package-native-inputs base)
         (replace "go-github-com-cilium-ebpf"
           (@ (px packages golang-xyz) go-github-com-cilium-ebpf))
         (prepend go-github-com-google-uuid))))))

(define-public opensnitch-ui
  (package
    (inherit (@ (gnu packages networking) opensnitch-ui))
    (version (package-version opensnitch-daemon))
    (source (package-source opensnitch-daemon))))

(define-public (opensnitch-ebpf-modules-for kernel name)
  "Return a package called NAME holding the OpenSnitch eBPF objects built
against KERNEL."
  (package
    (name name)
    (version (package-version opensnitch-daemon))
    (source (package-source opensnitch-daemon))
    (build-system linux-module-build-system)
    (arguments
     (list
      #:linux kernel
      #:tests? #f
      #:phases
      #~(modify-phases %standard-phases
          (replace 'build
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((kdir (search-input-directory inputs "lib/modules/build")))
                ;; The Makefile maps i686 and x86_64 to x86, but not i386.
                (when (equal? (getenv "ARCH") "i386")
                  (setenv "ARCH" "x86"))
                (invoke "make" "-C" "ebpf_prog"
                        (string-append "KERNEL_DIR=" kdir)
                        (string-append "KERNEL_HEADERS=" kdir)
                        (string-append "KERNEL_VER=" #$(package-version kernel))
                        (string-append "KERNEL_ARCH="
                                       #$(car (string-split
                                               (or (%current-target-system)
                                                   (%current-system))
                                               #\-)))
                        "CC=clang"))))
          (replace 'install
            (lambda _
              (let ((dest (string-append #$output "/lib/opensnitchd/ebpf")))
                (for-each (lambda (object)
                            (install-file object dest)
                            (invoke "llvm-strip" "-g"
                                    (string-append dest "/" (basename object))))
                          (find-files "ebpf_prog" "\\.o$")))))
          (delete 'strip))))
    (native-inputs (list clang llvm))
    (home-page "https://github.com/evilsocket/opensnitch")
    (synopsis "OpenSnitch eBPF process monitor modules")
    (description
     "This package provides the eBPF objects the OpenSnitch daemon loads to
follow process, connection and DNS events from the kernel.  The objects only
load into the kernel they were built against.")
    (license license:gpl3+)))

(define-public opensnitch-ebpf-modules
  (opensnitch-ebpf-modules-for linux-libre "opensnitch-ebpf-modules"))

(define-public opensnitch-ebpf-modules-nongnu
  (opensnitch-ebpf-modules-for (@ (nongnu packages linux) linux)
                               "opensnitch-ebpf-modules-nongnu"))
