;;; Package Repository for GNU Guix
;;; Copyright © 2026 Franz Geffke <mail@gofranz.com>

(define-module (px packages ai)
  #:use-module ((guix licenses) #:prefix license:)
  #:use-module (gnu packages admin)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages glib)
  #:use-module (gnu packages gnome)
  #:use-module (gnu packages gtk)
  #:use-module (gnu packages hardware)
  #:use-module (gnu packages libusb)
  #:use-module (gnu packages linux)
  #:use-module (gnu packages tls)
  #:use-module (gnu packages webkit)
  #:use-module (guix build-system cargo)
  #:use-module (guix download)
  #:use-module (guix git-download)
  #:use-module (guix gexp)
  #:use-module (guix packages)
  #:use-module (ice-9 match)
  #:use-module (nonguix build-system binary)
  #:use-module (nonguix build-system chromium-binary)
  #:use-module (nonguix licenses)
  #:use-module (gnu packages rust)
  #:use-module (gnu packages vulkan)
  #:use-module (px self))

(define-public claude-code
  (package
    (name "claude-code")
    (version "2.1.358")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/anthropics/claude-code/releases/download/v"
             version "/claude-linux-x64.tar.gz"))
       (file-name (string-append name "-" version "-linux-x64.tar.gz"))
       (sha256
        (base32 "0xm4b7fxv79shp84dv4hlzyvg392x035n7h1fjclxhh54na07w6b"))))
    (build-system binary-build-system)
    (arguments
     (list
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:patchelf-plan
      #~'(("claude" ()))
      #:install-plan
      #~'(("claude" "bin/claude-unwrapped"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'create-wrapper
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (bin (string-append out "/bin"))
                     (unwrapped (string-append bin "/claude-unwrapped"))
                     (wrapper (string-append bin "/claude")))
                (call-with-output-file wrapper
                  (lambda (port)
                    (format port "#!~a
export DISABLE_AUTOUPDATER=1
export DISABLE_INSTALLATION_CHECKS=1
exec ~a \"$@\"
"
                            (search-input-file inputs "bin/bash")
                            unwrapped)))
                (chmod wrapper #o755)))))))
    (inputs
     (list bash-minimal))
    (supported-systems '("x86_64-linux"))
    (home-page "https://github.com/anthropics/claude-code")
    (synopsis "Claude AI assistant for the terminal")
    (description
     "Claude Code is an agentic coding tool that lives in your terminal.
It can understand your codebase, edit files, run terminal commands, and
handle entire workflows.  This package disables auto-updates.")
    (license (nonfree "https://code.claude.com/docs/en/legal-and-compliance"))))

(define-public opencode
  (package
    (name "opencode")
    (version "2.6.7")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/anomalyco/opencode/releases/download/v"
             version "/opencode-linux-x64.tar.gz"))
       (sha256
        (base32 "05vjm25hnx5ydnsz11h2zma55v3zcckq52d1wc9aqq0j3vrsi32j"))))
    (build-system binary-build-system)
    (arguments
     (list
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:patchelf-plan
      #~'(("opencode" ()))
      #:install-plan
      #~'(("opencode" "bin/opencode-unwrapped"))
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'install 'create-wrapper
            (lambda* (#:key inputs outputs #:allow-other-keys)
              (let* ((out (assoc-ref outputs "out"))
                     (bin (string-append out "/bin"))
                     (unwrapped (string-append bin "/opencode-unwrapped"))
                     (wrapper (string-append bin "/opencode")))
                (call-with-output-file wrapper
                  (lambda (port)
                    (format port "#!~a
export OPENCODE_DISABLE_AUTOUPDATE=1
exec ~a \"$@\"
"
                            (search-input-file inputs "bin/bash")
                            unwrapped)))
                (chmod wrapper #o755)))))))
    (inputs
     (list bash-minimal))
    (supported-systems '("x86_64-linux"))
    (home-page "https://opencode.ai")
    (synopsis "AI coding agent for the terminal")
    (description
     "OpenCode is an open source AI coding agent with a terminal user
interface.  It works with many model providers and can edit files, run
commands, and use language servers.  This package installs the upstream
prebuilt binary and disables auto-updates.")
    (license license:expat)))

(define-public claude-desktop
  (package
    (name "claude-desktop")
    (version "19.56994.1")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://downloads.claude.ai/claude-desktop/apt/stable/pool/"
             "main/c/claude-desktop/claude-desktop_" version "_amd64.deb"))
       (file-name (string-append name "-" version ".deb"))
       (sha256
        (base32 "1c47x07lkcnk5fgjavdjbrxg1n5qx0b6sb5zhlsxb7k6d6cdy8bf"))))
    (build-system chromium-binary-build-system)
    (arguments
     (list
      ;; ~144MB deb, faster to fetch from Anthropic than a substitute.
      #:substitutable? #f
      #:wrapper-plan
      #~(map (lambda (file)
               (string-append "usr/lib/claude-desktop/" file))
             '("claude-desktop"
               "chrome-sandbox"
               "chrome_crashpad_handler"
               "libffmpeg.so"
               "libvk_swiftshader.so"
               "libvulkan.so.1"
               "resources/chrome-native-host"
               "resources/disclaimer"
               "resources/virtiofsd"
               "resources/app.asar.unpacked/node_modules/@ant/claude-native/claude-native-binding.node"
               "resources/app.asar.unpacked/node_modules/node-pty/prebuilds/linux-x64/pty.node"))
      #:install-plan
      #~'(("usr/lib/claude-desktop/" "/share/claude-desktop")
          ("usr/share/applications/" "/share/applications")
          ("usr/share/icons/" "/share/icons"))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'install 'patch-desktop
            (lambda _
              (substitute* "usr/share/applications/com.anthropic.Claude.desktop"
                (("Exec=claude-desktop")
                 (string-append "Exec=" #$output "/bin/claude-desktop")))))
          (add-before 'install-wrapper 'install-exe
            (lambda _
              (let ((bin (string-append #$output "/bin")))
                (mkdir-p bin)
                (symlink (string-append #$output
                                        "/share/claude-desktop/claude-desktop")
                         (string-append bin "/claude-desktop")))))
          ;; The main binary directly NEEDs the co-located libffmpeg.so and
          ;; the NSS libs (which live in nss/lib/nss); patchelf drops $ORIGIN
          ;; and only adds nss/lib, so point the RUNPATH at both.
          (add-after 'install-exe 'set-bundled-rpath
            (lambda* (#:key inputs #:allow-other-keys)
              (invoke "patchelf" "--add-rpath"
                      (string-append #$output "/share/claude-desktop" ":"
                                     (assoc-ref inputs "nss") "/lib/nss")
                      (string-append #$output
                                     "/share/claude-desktop/claude-desktop"))))
          ;; Chromium picks its password backend from the desktop environment;
          ;; on unrecognized ones (wlroots compositors such as niri) it falls
          ;; back to the plaintext store and won't persist logins.  Force
          ;; libsecret so it reaches whatever Secret Service is running.
          (add-after 'install-wrapper 'force-libsecret
            (lambda _
              (substitute* (string-append #$output "/bin/claude-desktop")
                (("claude-desktop/claude-desktop\" ")
                 "claude-desktop/claude-desktop\" --password-store=gnome-libsecret ")))))))
    (inputs
     (list libcap-ng libseccomp pipewire))
    (supported-systems '("x86_64-linux"))
    (home-page "https://claude.ai/download")
    (synopsis "Claude Desktop for Linux")
    (description
     "Claude Desktop is Anthropic's official desktop client for Claude,
bringing Chat, Cowork, and Claude Code into a single Electron application
with Model Context Protocol (MCP) support and system tray integration.

This package repackages the official Debian build from Anthropic's apt
repository, patching the bundled Chromium runtime for the Guix store.
Linux support is currently in beta.")
    (license (nonfree "https://www.anthropic.com/legal/consumer-terms"))))

;; Node's architecture tag, which names the bundled prebuilt addon directories.
(define (chatgpt-arch)
  (match (or (%current-system) (%current-target-system))
    ("x86_64-linux" "x64")
    ("aarch64-linux" "arm64")))

(define-public chatgpt
  (package
    (name "chatgpt")
    (version "26.1218.51550")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://persistent.oaistatic.com/codex-app-prod/linux/deb/"
             "pool/main/c/chatgpt/chatgpt_" version "_"
             (match (or (%current-system) (%current-target-system))
               ("x86_64-linux" "amd64")
               ("aarch64-linux" "arm64")) ".deb"))
       (file-name (string-append name "-" version ".deb"))
       (sha256
        (base32
         (match (or (%current-system) (%current-target-system))
           ("x86_64-linux" "00a28h09m29nsgzl3jb97v9f3mdypvqwbwvva3sp2z2fz2cn68yb")
           ("aarch64-linux" "09pcxcp5x2k8fybsnd0yimp14jhyvxbcg8g1fg2kps3aamxbgvmm"))))))
    (build-system chromium-binary-build-system)
    (arguments
     (list
      ;; ~390MB deb, faster to fetch from OpenAI than a substitute.
      #:substitutable? #f
      #:wrapper-plan
      #~(let ((arch #$(chatgpt-arch))
              ;; These prebuilt addons are named after the ABI, not the arch.
              (napi #$(match (or (%current-system) (%current-target-system))
                        ("x86_64-linux" "node.napi.glibc.node")
                        ("aarch64-linux" "node.napi.armv8.node")))
              (level #$(match (or (%current-system) (%current-target-system))
                         ("x86_64-linux" "classic-level.node")
                         ("aarch64-linux" "classic-level.armv8.node"))))
          (map (lambda (file)
                 (string-append "usr/lib/chatgpt/" file))
               (list "ChatGPT"
                     "browser_crashpad_handler"
                     "libEGL.so"
                     "libGLESv2.so"
                     "libvk_swiftshader.so"
                     "libvulkan.so.1"
                     "resources/node"
                     "resources/native/browser-use-peer-authorization.node"
                     "resources/native/hid-topology-watcher.node"
                     "resources/native/remote-control-device-key.node"
                     "resources/native/shared-texture.node"
                     "resources/app.asar.unpacked/node_modules/better-sqlite3/build/Release/better_sqlite3.node"
                     "resources/app.asar.unpacked/node_modules/node-pty/build/Release/pty.node"
                     (string-append "resources/app.asar.unpacked/node_modules/@parcel/watcher-linux-"
                                    arch "-glibc/watcher.node")
                     (string-append "resources/app.asar.unpacked/node_modules/@worklouder/device-kit-oai/node_modules/@worklouder/wl-device-kit/dist/native/linux/"
                                    arch "/serial_control.node")
                     (string-append "resources/app.asar.unpacked/node_modules/@worklouder/device-kit-oai/node_modules/@worklouder/wl-device-kit/node_modules/node-hid/prebuilds/HID-linux-"
                                    arch "/node-napi-v4.node")
                     (string-append "resources/app.asar.unpacked/node_modules/@worklouder/device-kit-oai/node_modules/@worklouder/wl-device-kit/node_modules/node-hid/prebuilds/HID_hidraw-linux-"
                                    arch "/node-napi-v4.node")
                     (string-append "resources/app.asar.unpacked/node_modules/@worklouder/device-kit-oai/node_modules/@worklouder/wl-device-kit/node_modules/serialport/node_modules/@serialport/bindings-cpp/prebuilds/linux-"
                                    arch "/" napi)
                     (string-append "resources/plugins/openai-bundled/plugins/browser/node_modules/classic-level/prebuilds/linux-"
                                    arch "/" level)
                     (string-append "resources/cua_node/lib/node_modules/classic-level/prebuilds/linux-"
                                    arch "/" level)
                     (string-append "resources/plugins/openai-bundled/plugins/chrome/extension-host/linux/"
                                    arch "/extension-host")
                     "resources/cua_node/bin/node"
                     (string-append "resources/cua_node/lib/node_modules/.bin/sky_linux_" arch)
                     (string-append "resources/cua_node/lib/node_modules/@oai/sky/bin/linux/sky_linux_"
                                    arch)
                     (string-append "resources/cua_node/lib/node_modules/@oai/cua/bin/linux/sky_linux_"
                                    arch)
                     (string-append "resources/cua_node/lib/node_modules/@img/sharp-libvips-linux-"
                                    arch "/lib/libvips-cpp.so.8.18.8")
                     (string-append "resources/cua_node/lib/node_modules/@img/sharp-linux-"
                                    arch "/lib/sharp-linux-" arch "-0.35.6.node"))))
      #:install-plan
      #~'(("usr/lib/chatgpt/" "/share/chatgpt")
          ("usr/share/applications/" "/share/applications")
          ("usr/share/pixmaps/" "/share/pixmaps"))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'install 'patch-desktop
            (lambda _
              (substitute* "usr/share/applications/chatgpt.desktop"
                (("Exec=chatgpt")
                 (string-append "Exec=" #$output "/bin/chatgpt")))))
          (add-before 'install-wrapper 'install-exe
            (lambda _
              (let ((bin (string-append #$output "/bin")))
                (mkdir-p bin)
                (symlink (string-append #$output "/share/chatgpt/ChatGPT")
                         (string-append bin "/chatgpt")))))
          ;; Chromium loads the co-located libEGL/libGLESv2/swiftshader by
          ;; name, and NSS lives one level deeper than patchelf's "/lib".
          (add-after 'install-exe 'set-bundled-rpath
            (lambda* (#:key inputs #:allow-other-keys)
              (invoke "patchelf" "--add-rpath"
                      (string-append #$output "/share/chatgpt" ":"
                                     (assoc-ref inputs "nss") "/lib/nss")
                      (string-append #$output "/share/chatgpt/ChatGPT"))
              ;; patchelf replaced sharp's $ORIGIN-relative RUNPATH, which is
              ;; how it finds its own libvips.
              (invoke "patchelf" "--add-rpath"
                      (string-append "$ORIGIN/../../sharp-libvips-linux-"
                                     #$(chatgpt-arch) "/lib")
                      (string-append
                       #$output "/share/chatgpt/resources/cua_node/lib"
                       "/node_modules/@img/sharp-linux-" #$(chatgpt-arch) "/lib"
                       "/sharp-linux-" #$(chatgpt-arch) "-0.35.6.node"))))
          ;; Chromium picks its password backend from the desktop environment;
          ;; on unrecognized ones (wlroots compositors such as niri) it falls
          ;; back to the plaintext store and won't persist logins.  Force
          ;; libsecret so it reaches whatever Secret Service is running.
          (add-after 'install-wrapper 'force-libsecret
            (lambda _
              (substitute* (string-append #$output "/bin/chatgpt")
                (("share/chatgpt/ChatGPT\" ")
                 "share/chatgpt/ChatGPT\" --password-store=gnome-libsecret ")))))))
    (inputs
     (list gdk-pixbuf libusb openssl tpm2-tss))
    (supported-systems '("x86_64-linux" "aarch64-linux"))
    (home-page "https://developers.openai.com/codex/app")
    (synopsis "ChatGPT desktop client for Linux")
    (description
     "The ChatGPT desktop app brings ChatGPT, Work and Codex together in a
single Electron application, with access to local files and projects.

This package repackages the official Debian build from OpenAI's apt
repository, patching the bundled Chromium runtime for the Guix store.
Linux support is currently a preview; Computer Use is not available on it.")
    (license (nonfree "https://openai.com/policies/terms-of-use/"))))

(define-public orca-ide
  (package
    (name "orca-ide")
    (version "1.4.321")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://github.com/stablyai/orca/releases/download/v"
                           version "/orca-ide_" version "_amd64.deb"))
       (file-name (string-append name "-" version ".deb"))
       (sha256
        (base32 "0s6l5m2y40kvbkfbc5y4gd89k5g3ih6swcy60md8snl2px6ik4xm"))))
    (build-system chromium-binary-build-system)
    (arguments
     (list
      ;; ~190MB deb, faster to fetch from GitHub than a substitute.
      #:substitutable? #f
      ;; orcad-template ships unpatched runtimes that get copied to remote hosts.
      #:validate-runpath? #f
      #:wrapper-plan
      #~(append
         (map (lambda (file)
                (string-append "opt/Orca/" file))
              '("orca-ide"
                "chrome-sandbox"
                "chrome_crashpad_handler"
                "libffmpeg.so"
                "libvk_swiftshader.so"
                "libvulkan.so.1"
                "resources/agent-browser-linux-x64"
                "resources/bin/orca-wayland-clipboard"
                "resources/node_modules/@parcel/watcher-linux-x64-glibc/watcher.node"
                "resources/node_modules/node-pty/build/Release/pty.node"
                "resources/node_modules/@koromix/koffi-linux-x64/linux_x64/koffi.node"
                "resources/bin/orca-provider-exec"
                "resources/bin/orca-worktree-cow-clone"
                "resources/bin/journal-file-lock"))
         ;; Patching drops $ORIGIN; the ggml backends load their siblings.
         (let ((dir "resources/node_modules/@transcribe-cpp/linux-x64-cpu-vulkan/"))
           (map (lambda (lib)
                  (list (string-append "opt/Orca/" dir lib)
                        `(("out" ,(string-append "/share/orca-ide/" dir))
                          ("out" "/share/orca-ide"))))
                '("libtranscribe.so" "libggml.so" "libggml-base.so"
                  "libggml-vulkan.so" "libggml-cpu-x64.so"
                  "libggml-cpu-sse42.so" "libggml-cpu-sandybridge.so"
                  "libggml-cpu-ivybridge.so" "libggml-cpu-piledriver.so"
                  "libggml-cpu-haswell.so" "libggml-cpu-skylakex.so"
                  "libggml-cpu-cannonlake.so" "libggml-cpu-cascadelake.so"
                  "libggml-cpu-icelake.so" "libggml-cpu-cooperlake.so"
                  "libggml-cpu-zen4.so" "libggml-cpu-alderlake.so"
                  "libggml-cpu-sapphirerapids.so"))))
      #:install-plan
      #~'(("opt/Orca/" "/share/orca-ide")
          ("usr/share/applications/" "/share/applications")
          ("usr/share/icons/" "/share/icons"))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'install 'patch-sources
            (lambda* (#:key inputs #:allow-other-keys)
              (substitute* "usr/share/applications/orca-ide.desktop"
                (("Exec=/opt/Orca/orca-ide")
                 (string-append "Exec=" #$output "/bin/orca-ide-desktop")))
              (substitute* "opt/Orca/resources/bin/orca-ide"
                (("#!/usr/bin/env bash")
                 (string-append "#!" (search-input-file inputs "bin/bash"))))))
          ;; orca-ide is the upstream CLI (`orca-ide open` starts the app);
          ;; the desktop entry launches Electron directly so it gets %U.
          (add-before 'install-wrapper 'install-exe
            (lambda _
              (let ((bin (string-append #$output "/bin"))
                    (app (string-append #$output "/share/orca-ide")))
                (mkdir-p bin)
                (symlink (string-append app "/resources/bin/orca-ide")
                         (string-append bin "/orca-ide"))
                (symlink (string-append app "/orca-ide")
                         (string-append bin "/orca-ide-desktop")))))
          ;; patchelf drops $ORIGIN, which the main binary needs for
          ;; libffmpeg.so.
          (add-after 'install-exe 'set-bundled-rpath
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((app (string-append #$output "/share/orca-ide")))
                (invoke "patchelf" "--add-rpath"
                        (string-append app ":" (assoc-ref inputs "nss")
                                       "/lib/nss")
                        (string-append app "/orca-ide")))))
          ;; A Bun executable segfaults once patchelf rewrites its RPATH.
          (add-after 'install-exe 'set-runtime-interpreter
            (lambda* (#:key inputs #:allow-other-keys)
              (invoke "patchelf" "--set-interpreter"
                      (search-input-file inputs "/lib/ld-linux-x86-64.so.2")
                      (string-append #$output "/share/orca-ide/resources/"
                                     "runtime/bun-aot/orca-runtime"))))
          ;; Chromium picks its password backend from the desktop environment;
          ;; on unrecognized ones (wlroots compositors such as niri) it falls
          ;; back to the plaintext store and won't persist logins.  Force
          ;; libsecret so it reaches whatever Secret Service is running.
          (add-after 'install-wrapper 'force-libsecret
            (lambda _
              (substitute* (string-append #$output "/bin/orca-ide-desktop")
                (("share/orca-ide/orca-ide\" ")
                 "share/orca-ide/orca-ide\" --password-store=gnome-libsecret ")))))))
    (supported-systems '("x86_64-linux"))
    (home-page "https://orca.dev")
    (synopsis "Desktop IDE for running parallel coding agents")
    (description
     "Orca runs a fleet of coding agents such as Claude Code and Codex side by
side, each in its own git worktree, using your own subscriptions.  It bundles
terminals, a diff and review view, a built-in browser for agents, and a remote
runtime for running agents on SSH hosts.

This package repackages the official Debian build, patching the bundled
Chromium runtime for the Guix store.")
    (license license:expat)))

(define-public openchamber
  (package
    (name "openchamber")
    (version "2.12.0")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/openchamber/openchamber/releases/download/v"
             version "/OpenChamber-" version "-linux-amd64.deb"))
       (file-name (string-append name "-" version ".deb"))
       (sha256
        (base32 "1a6gclha1l7vqsq3jksrwq63ngpm11p96cw1224cdj5r97cxp7zn"))))
    (build-system chromium-binary-build-system)
    (arguments
     (list
      ;; ~170MB deb, faster to fetch from GitHub than a substitute.
      #:substitutable? #f
      #:wrapper-plan
      #~(append
         (map (lambda (file)
                (string-append "opt/OpenChamber/" file))
              '("openchamber"
                "chrome-sandbox"
                "chrome_crashpad_handler"
                "libffmpeg.so"
                "libvk_swiftshader.so"
                "libvulkan.so.1"
                "resources/notifier/openchamber-notifier"
                "resources/window-blur/openchamber-window-blur"
                "resources/app.asar.unpacked/node_modules/node-pty/bin/linux-x64-150/node-pty.node"
                "resources/app.asar.unpacked/node_modules/node-pty/build/Release/pty.node"
                "resources/app.asar.unpacked/node_modules/node-pty/prebuilds/linux-x64/pty.node"
                "resources/opencode-server/assets/@ff-labs/fff-bin-linux-x64-gnu/libfff_c.so"
                "resources/opencode-server/assets/@lydell/node-pty-linux-x64/prebuilds/linux-x64/pty.node"
                "resources/opencode-server/assets/@opencode/pty-linux-x64-gnu/bin/opencode-pty"
                "resources/opencode-server/assets/@parcel/watcher-linux-x64-glibc/watcher.node"
                "resources/opencode-server/assets/@yuuang/ffi-rs-linux-x64-gnu/ffi-rs.linux-x64-gnu.node"))
         ;; Patching drops $ORIGIN; the speech addons load their siblings.
         (append-map
          (lambda (entry)
            (let ((dir (string-append "resources/app.asar.unpacked/node_modules/"
                                      (car entry) "/")))
              (map (lambda (file)
                     (list (string-append "opt/OpenChamber/" dir file)
                           `(("out" ,(string-append "/share/openchamber/"
                                                    dir)))))
                   (cdr entry))))
          '(("sherpa-onnx-linux-x64"
             "sherpa-onnx.node" "libsherpa-onnx-c-api.so" "libonnxruntime.so")
            ("piper-phonemize-linux-x64"
             "piper-phonemize.node" "libpiper_phonemize_core.so"))))
      #:install-plan
      #~'(("opt/OpenChamber/" "/share/openchamber")
          ("usr/share/applications/" "/share/applications")
          ("usr/share/icons/" "/share/icons"))
      #:modules
      '((nonguix build chromium-binary-build-system)
        (guix build utils)
        (nonguix build utils)
        (srfi srfi-1))
      #:phases
      #~(modify-phases %standard-phases
          (add-before 'install 'patch-desktop
            (lambda _
              (substitute* "usr/share/applications/openchamber.desktop"
                (("Exec=/opt/OpenChamber/openchamber")
                 (string-append "Exec=" #$output "/bin/openchamber")))))
          ;; With these files the app downloads new releases and installs them
          ;; with "pkexec apt".
          (add-before 'install 'disable-updater
            (lambda _
              (delete-file "opt/OpenChamber/resources/package-type")
              (delete-file "opt/OpenChamber/resources/app-update.yml")))
          (add-before 'install-wrapper 'install-exe
            (lambda _
              (let ((bin (string-append #$output "/bin")))
                (mkdir-p bin)
                (symlink (string-append #$output
                                        "/share/openchamber/openchamber")
                         (string-append bin "/openchamber")))))
          ;; patchelf drops $ORIGIN, which the main binary needs for
          ;; libffmpeg.so.
          (add-after 'install-exe 'set-bundled-rpath
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((app (string-append #$output "/share/openchamber")))
                (invoke "patchelf" "--add-rpath"
                        (string-append app ":" (assoc-ref inputs "nss")
                                       "/lib/nss")
                        (string-append app "/openchamber")))))
          ;; Chromium picks its password backend from the desktop environment;
          ;; on unrecognized ones (wlroots compositors such as niri) it falls
          ;; back to the plaintext store and won't persist logins.  Force
          ;; libsecret so it reaches whatever Secret Service is running.
          (add-after 'install-wrapper 'force-libsecret
            (lambda _
              (substitute* (string-append #$output "/bin/openchamber")
                (("share/openchamber/openchamber\" ")
                 "share/openchamber/openchamber\" --password-store=gnome-libsecret ")))))))
    (supported-systems '("x86_64-linux"))
    (home-page "https://openchamber.dev")
    (synopsis "Desktop workspace for OpenCode agents")
    (description
     "OpenChamber is a desktop workspace for AI coding agents, built on
OpenCode.  It runs one agent or coordinates several, with chat, diff and Git
views, terminals, a built-in browser and scheduled tasks, and connects to
OpenChamber on other machines.  The OpenCode server is bundled.

This package repackages the official Debian build, patching the bundled
Chromium runtime for the Guix store and disabling the built-in updater.")
    (license license:expat)))

(define-public maple
  (package
    (name "maple")
    (version "3.4.14")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/MaplePrivacyLabs/Maple/releases/download/v"
             version "/Maple_" version "_amd64.deb"))
       (sha256
        (base32 "0zc71kqg1vjjllm830jx3ck9jfj5vncy149gkhas8s1lb1qmf5sg"))))
    (supported-systems '("x86_64-linux"))
    (build-system binary-build-system)
    (arguments
     (list
      #:install-plan
      #~'(("usr/bin/maple" "bin/")
          ("usr/lib/maple/" "lib/maple/")
          ("usr/share/" "share/"))
      #:patchelf-plan
      #~'(("usr/bin/maple" ("glibc" "gcc" "gtk+" "webkitgtk-for-gtk3" "glib"
                            "dbus" "cairo" "gdk-pixbuf" "libsoup"))
          ("usr/lib/maple/libonnxruntime.so" ("glibc" "gcc")))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda* (#:key source #:allow-other-keys)
              (invoke "ar" "x" source)
              (invoke "tar" "-xzf" "data.tar.gz")))
          (add-after 'unpack 'patch-desktop
            (lambda _
              (substitute* "usr/share/applications/Maple.desktop"
                (("Exec=maple")
                 (string-append "Exec=" #$output "/bin/maple")))))
          (add-after 'install 'wrap-binary
            (lambda _
              (wrap-program (string-append #$output "/bin/maple")
                `("ORT_DYLIB_PATH" =
                  (,(string-append #$output "/lib/maple/libonnxruntime.so")))
                `("GIO_EXTRA_MODULES" prefix
                  (,#$(file-append glib-networking "/lib/gio/modules")))))))))
    (native-inputs (list binutils tar gzip))
    (inputs (list cairo
                  dbus
                  `(,gcc "lib")
                  gdk-pixbuf
                  glib
                  glib-networking
                  glibc
                  gtk+
                  libsoup
                  webkitgtk-for-gtk3))
    (home-page "https://trymaple.ai")
    (synopsis "End-to-end encrypted AI chat client")
    (description
     "Maple is a private AI chat client.  Conversations are encrypted on the
device and processed inside secure enclaves, so the service operator cannot
read them.

This package repackages the official Debian build of the Tauri desktop app.")
    (license license:expat)))

(define-public ollama
  (package
    (name "ollama")
    (version "0.40.19")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://github.com/ollama/ollama/releases/download/v"
             version "/ollama-linux-"
             (match (or (%current-system) (%current-target-system))
               ("x86_64-linux" "amd64")
               ("aarch64-linux" "arm64")) ".tar.zst"))
       (sha256
        (base32
         (match (or (%current-system) (%current-target-system))
           ("x86_64-linux" "03q7s89xdps79i8q4zb27za7pw5xpwai929c3b2z90hwv6frzfcf")
           ("aarch64-linux" "0wmw9mp4w2hmia7wlhqdgl7w9wxk1k3rgd2mjv2773b24s4dvq99"))))))
    (build-system binary-build-system)
    (arguments
     (list
      #:strip-binaries? #f
      #:validate-runpath? #f
      #:patchelf-plan
      #~'(("bin/ollama" ("glibc" "gcc")))
      #:install-plan
      #~'(("bin/ollama" "bin/")
          ("lib/ollama" "lib/"))
      #:phases
      #~(modify-phases %standard-phases
          (replace 'unpack
            (lambda* (#:key inputs #:allow-other-keys)
              ;; The CUDA libraries are 2.5 GB and need NVIDIA's driver.
              (invoke "tar" "--use-compress-program=zstd" "-xf"
                      (assoc-ref inputs "source")
                      "--exclude=*/cuda_*")))
          ;; llama-server and the backends it loads, whose names differ by
          ;; architecture.
          (add-after 'patchelf 'patchelf-runners
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((interpreter
                     (car (find-files (string-append (assoc-ref inputs "glibc")
                                                     "/lib")
                                      "^ld-linux.*\\.so")))
                    (rpath
                     (string-join
                      (cons (string-append #$output "/lib/ollama")
                            (map (lambda (input)
                                   (string-append (assoc-ref inputs input)
                                                  "/lib"))
                                 '("glibc" "gcc" "vulkan-loader")))
                      ":")))
                (for-each
                 (lambda (file)
                   (make-file-writable file)
                   (invoke "patchelf" "--set-rpath" rpath file)
                   (unless (string-contains file ".so")
                     (invoke "patchelf" "--set-interpreter" interpreter file)))
                 (filter elf-file? (find-files "lib/ollama")))))))))
    (native-inputs
     (list zstd))
    (inputs
     (list glibc
           `(,gcc "lib")
           vulkan-loader))
    (supported-systems '("x86_64-linux" "aarch64-linux"))
    (home-page "https://ollama.com")
    (synopsis "Run large language models locally")
    (description
     "Ollama allows you to run large language models locally.
It provides a simple API for creating, running and managing models,
as well as a library of pre-built models that can be easily used.  This
package runs models on the CPU or, on x86_64, on a GPU through Vulkan; it
doesn't include the CUDA libraries.")
    (license license:expat)))

(define-public tku
  (package
    (name "tku")
    (version "0.2.1")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/franzos/tku")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "1811dq7rv051njdh2ss9g7n4jm3zy1r64dgbjkri15r3l3abcshd"))))
    (build-system cargo-build-system)
    (arguments
     (list
      #:rust rust-1.89
      #:install-source? #f
      #:tests? #t
      #:phases
      #~(modify-phases %standard-phases
          (delete 'check-for-pregenerated-files)
          (add-after 'unpack 'patch-test-shebangs
            (lambda _
              (substitute* "src/creds.rs"
                (("#!/bin/sh") (string-append "#!" (which "sh")))))))))
    (inputs
     (px-cargo-inputs 'tku))
    (home-page "https://github.com/franzos/tku")
    (synopsis "Token usage CLI for AI coding assistants")
    (description
     "TKU is a command-line tool for tracking token usage and costs across
multiple AI coding assistants. It scans local session files, fetches live
pricing, and shows aggregated reports by day, month, session, or model.")
    (license license:expat)))
