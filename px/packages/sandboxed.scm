;;; Package Repository for GNU Guix
;;; Copyright © 2026 Franz Geffke <mail@gofranz.com>

(define-module (px packages sandboxed)
  #:use-module ((gnu packages audio) #:select (audacity))
  #:use-module (gnu packages bittorrent)
  #:use-module ((gnu packages chromium) #:select (ungoogled-chromium))
  #:use-module (gnu packages ebook)
  #:use-module (gnu packages fediverse)
  #:use-module ((gnu packages finance) #:select (electrum))
  #:use-module (gnu packages gimp)
  #:use-module ((gnu packages gnuzilla) #:select (icecat))
  #:use-module ((gnu packages gnome) #:select (eog fractal loupe rhythmbox))
  #:use-module (gnu packages gnome-circle)
  #:use-module ((gnu packages graphics) #:select (blender))
  #:use-module (gnu packages inkscape)
  #:use-module (gnu packages kodi)
  #:use-module ((gnu packages kde-graphics) #:select (okular))
  #:use-module ((gnu packages kde-multimedia) #:select (kdenlive))
  #:use-module ((gnu packages libreoffice) #:select (libreoffice))
  #:use-module ((gnu packages mail) #:select (claws-mail))
  #:use-module (gnu packages librewolf)
  #:use-module (gnu packages messaging)
  #:use-module (gnu packages nicotine)
  #:use-module ((gnu packages password-utils) #:select (keepassxc))
  #:use-module ((gnu packages pdf) #:select (xournalpp zathura))
  #:use-module (gnu packages photo)
  #:use-module (gnu packages telegram)
  #:use-module ((gnu packages telephony) #:select (mumble))
  #:use-module (gnu packages tor-browsers)
  #:use-module (gnu packages video)
  #:use-module ((gnu packages web) #:select (kiwix-desktop))
  #:use-module ((gnu packages web-browsers) #:select (lagrange qutebrowser))
  #:use-module ((nongnu packages chrome) #:select (google-chrome-stable))
  #:use-module (nongnu packages messaging)
  #:use-module ((nongnu packages mozilla) #:select (firefox))
  #:use-module (nongnu packages password-utils)
  #:use-module (nongnu packages productivity)
  #:use-module ((px packages databases) #:select (dbeaver))
  #:use-module ((px packages browser) #:select (ladybird))
  #:use-module (px packages desktop-tools)
  #:use-module (px packages document)
  #:use-module (px packages gnuzilla)
  #:use-module (px packages graphics)
  #:use-module (px packages maths)
  #:use-module (px packages music)
  #:use-module ((px packages networking) #:select (halloy))
  #:use-module ((px packages security) #:select (autofirma))
  #:use-module ((px packages tools) #:select (bruno))
  #:use-module ((px packages version-control)
                #:select (gitkraken github-desktop))
  #:use-module (px sandbox))

(define-public amberol-sandboxed
  (sandboxed amberol
             (sandbox-policy
              (read-only-paths '("Music" ".cache/fontconfig"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=io.bassi.Amberol"
                         "--own=org.mpris.MediaPlayer2.io.bassi.Amberol"))))))

(define-public anytype-sandboxed
  (sandboxed anytype
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/anytype" "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '(;; Chromium appends its PID, always 2 in the sandbox.
                         "--own=org.freedesktop.StatusNotifierItem-2-1"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.kde.StatusNotifierWatcher"
                         "--talk=org.freedesktop.secrets"))))))

(define-public appflowy-sandboxed
  (sandboxed appflowy
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".local/share/io.appflowy.appflowy"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=io.appflowy.appflowy"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.freedesktop.secrets"))))))

(define-public audacity-sandboxed
  (sandboxed audacity
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/audacity" ".local/share/audacity"
                                ".local/state/audacity" "Music"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules %portal-settings-dbus-rules))))

(define-public autofirma-sandboxed
  (sandboxed autofirma
             (sandbox-policy
              ;; Certificates in the NSS database, and smartcards through
              ;; pcscd.
              (read-only-paths '(".pki/nssdb" "/run/pcscd" ".cache/fontconfig"))
              ;; Signed files are written next to the originals.
              (writable-paths '(".afirma" ".java/.userPrefs/es/gob" "Documents"))
              (file-arguments? #t)
              ;; Browsers reach it through a local socket.
              (network? #t)
              ;; Swing is X11 only.
              (x11? #t))))

(define-public bitwarden-desktop-sandboxed
  (sandboxed bitwarden-desktop
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/Bitwarden" "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '(;; Chromium appends its PID, always 2 in the sandbox.
                         "--own=org.freedesktop.StatusNotifierItem-2-1"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.kde.StatusNotifierWatcher"
                         "--talk=org.freedesktop.secrets"))))))

(define-public bitwig-studio-sandboxed
  (sandboxed bitwig-studio
             (sandbox-policy
              (read-only-paths '("/etc/machine-id" ".cache/fontconfig"))
              ;; Settings, then projects and the downloaded sound library.
              (writable-paths '(".BitwigStudio" "Bitwig Studio"))
              (file-arguments? #t)
              (network? #t)
              ;; Built for X11 only.
              (x11? #t)
              (gpu? #t)
              (audio? #t))))

(define-public blender-sandboxed
  (sandboxed blender
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/blender" ".cache/blender" "Documents"))
              (file-arguments? #t)
              ;; Built for X11 only.
              (x11? #t)
              (gpu? #t)
              (audio? #t))))

(define-public bruno-sandboxed
  (sandboxed bruno
             (sandbox-policy
              ;; Stored secrets are encrypted with the machine ID, read
              ;; through a shell.
              (read-only-paths '("/bin/sh" "/etc/machine-id" ".cache/fontconfig"))
              ;; The default location for new collections.
              (writable-paths '(".config/bruno" "bruno"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--talk=org.freedesktop.Notifications"
                         "--talk=org.freedesktop.secrets"))))))

(define-public calibre-sandboxed
  (sandboxed calibre
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/calibre" ".cache/calibre"
                                "Calibre Library" "Downloads"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--talk=org.freedesktop.Notifications"))))))

(define-public celluloid-sandboxed
  (sandboxed celluloid
             (sandbox-policy
              (read-only-paths '(".config/mpv" ".cache/fontconfig"))
              (writable-paths '(".config/celluloid" ".cache/mpv"
                                ".local/state/mpv"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=io.github.celluloid_player.Celluloid"
                         "--own=org.mpris.MediaPlayer2.io.github.celluloid_player.Celluloid"))))))

(define-public claws-mail-sandboxed
  (sandboxed claws-mail
             (sandbox-policy
              (read-only-paths '(".config/gtk-3.0/settings.ini"
                                 ".cache/fontconfig"))
              ;; Local folders are in ~/Mail by default.
              (writable-paths '(".claws-mail" "Mail" "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--talk=org.freedesktop.Notifications"))))))

(define-public darktable-sandboxed
  (sandboxed darktable
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/darktable" ".cache/darktable"
                                "Pictures"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (dbus-rules %portal-settings-dbus-rules))))

(define-public dbeaver-sandboxed
  (sandboxed dbeaver
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              ;; Workspace, connections and downloaded drivers.
              (writable-paths '(".local/share/DBeaverData" ".eclipse" ".swt"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (ssh-agent? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--talk=org.freedesktop.Notifications"
                         "--talk=org.freedesktop.secrets"))))))

(define-public deluge-sandboxed
  (sandboxed deluge
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/deluge" "Downloads"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--talk=org.freedesktop.Notifications"))))))

(define-public dino-sandboxed
  (sandboxed dino
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".local/share/dino" "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (camera? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=im.dino.Dino"
                         "--talk=org.freedesktop.Notifications"))))))

(define-public electrum-sandboxed
  (sandboxed electrum
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              ;; Wallets are in here too.
              (writable-paths '(".electrum"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '(;; Qt appends its PID, always 2 in the sandbox.
                         "--own=org.kde.StatusNotifierItem-2-1"
                         "--talk=org.kde.StatusNotifierWatcher"))))))

(define-public element-desktop-sandboxed
  (sandboxed element-desktop
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/Element" "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (camera? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       %portal-screencast-dbus-rules
                       '(;; Chromium appends its PID, always 2 in the sandbox.
                         "--own=org.freedesktop.StatusNotifierItem-2-1"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.kde.StatusNotifierWatcher"))))))

(define-public eog-sandboxed
  (sandboxed eog
             (sandbox-policy
              (read-only-paths '("Pictures" ".cache/fontconfig"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=org.gnome.eog"))))))

(define-public firefox-sandboxed
  (sandboxed firefox
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              ;; Firefox keeps profiles here whenever the directory exists.
              (writable-paths '(".mozilla/firefox" ".cache/mozilla" "Downloads"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (camera? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       %portal-screencast-dbus-rules
                       '(;; Remote control by later launches, to open links.
                         "--own=org.mozilla.firefox.*"
                         "--own=org.mpris.MediaPlayer2.firefox.*"
                         "--talk=org.freedesktop.Notifications"))))))

(define-public fractal-sandboxed
  (sandboxed fractal
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".local/share/fractal" ".cache/fractal"
                                "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=org.gnome.Fractal"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.freedesktop.secrets"))))))

(define-public gajim-sandboxed
  (sandboxed gajim
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/gajim" ".local/share/gajim"
                                ".cache/gajim" "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=org.gajim.Gajim"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.freedesktop.secrets"))))))

(define-public fragments-sandboxed
  (sandboxed fragments
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/fragments" ".cache/fragments" "Downloads"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=de.haeckerfelix.Fragments"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.freedesktop.secrets"))))))

(define-public github-desktop-sandboxed
  (sandboxed github-desktop
             (sandbox-policy
              (read-only-paths '(".gitconfig" ".config/git" ".cache/fontconfig"))
              (writable-paths '(".config/GitHub Desktop" "Documents/GitHub"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (user-namespaces? #t)
              (ssh-agent? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '(;; Chromium appends its PID, always 2 in the sandbox.
                         "--own=org.freedesktop.StatusNotifierItem-2-1"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.kde.StatusNotifierWatcher"
                         "--talk=org.freedesktop.secrets"))))))

(define-public gimp-sandboxed
  (sandboxed gimp
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/GIMP" ".cache/gimp" "Pictures"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=org.gimp.GIMP.*"))))))

(define-public google-chrome-stable-sandboxed
  (sandboxed google-chrome-stable
             (sandbox-policy
              ;; Managed policies are read from /etc/opt/chrome.
              (read-only-paths '("/etc/opt/chrome" ".cache/fontconfig"))
              (writable-paths '(".config/google-chrome" ".cache/google-chrome"
                                "Downloads"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (camera? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       %portal-screencast-dbus-rules
                       '(;; Chromium appends its PID, always 2 in the sandbox.
                         "--own=org.mpris.MediaPlayer2.chromium.instance2"
                         "--talk=org.freedesktop.Notifications"
                         ;; Passwords and cookies are encrypted with a key kept here.
                         "--talk=org.freedesktop.secrets"))))))

(define-public hexchat-sandboxed
  (sandboxed hexchat
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              ;; Files received over DCC go to Downloads.
              (writable-paths '(".config/hexchat" "Downloads"))
              (network? #t)
              ;; GTK 2 is X11 only.
              (x11? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--talk=org.freedesktop.Notifications"))))))

(define-public icecat-sandboxed
  (sandboxed icecat
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".mozilla/icecat" ".cache/mozilla/icecat"
                                "Downloads"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (camera? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       %portal-screencast-dbus-rules
                       '(;; Remote control by later launches, to open links.
                         "--own=org.mozilla.icecat.*"
                         "--own=org.mpris.MediaPlayer2.icecat.*"
                         "--talk=org.freedesktop.Notifications"))))))

(define-public gitkraken-sandboxed
  (sandboxed gitkraken
             (sandbox-policy
              (read-only-paths '(".gitconfig" ".config/git" ".cache/fontconfig"))
              ;; GitKraken clones into $HOME unless its clone path is set to
              ;; this directory.
              (writable-paths '(".gitkraken" ".config/GitKraken" "gitkraken"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (user-namespaces? #t)
              (ssh-agent? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '(;; Chromium appends its PID, always 2 in the sandbox.
                         "--own=org.freedesktop.StatusNotifierItem-2-1"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.kde.StatusNotifierWatcher"
                         "--talk=org.freedesktop.secrets"))))))

(define-public halloy-sandboxed
  (sandboxed halloy
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/halloy" ".local/share/halloy"
                                "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--talk=org.freedesktop.Notifications"))))))

(define-public inkscape-sandboxed
  (sandboxed inkscape
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/inkscape" ".cache/inkscape" "Pictures"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=org.inkscape.Inkscape"))))))

(define-public kdenlive-sandboxed
  (sandboxed kdenlive
             (sandbox-policy
              (read-only-paths '(".config/kdenliverc" ".cache/fontconfig"))
              (writable-paths '(".local/share/kdenlive" ".cache/kdenlive"
                                "Videos"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '(;; KDE appends its PID, always 2 in the sandbox.
                         "--own=org.kde.kdenlive-2"))))))

(define-public keepassxc-sandboxed
  (sandboxed keepassxc
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/keepassxc" ".local/state/keepassxc" "Passwords"
                                ;; The socket browser extensions connect to.
                                "$XDG_RUNTIME_DIR/app/org.keepassxc.KeePassXC"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              ;; Adds keys to the agent when a database is unlocked.
              (ssh-agent? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=org.keepassxc.KeePassXC.MainWindow"
                         ;; Serves passwords to other programs, if enabled.
                         "--own=org.freedesktop.secrets"
                         ;; Qt appends its PID, always 2 in the sandbox.
                         "--own=org.kde.StatusNotifierItem-2-1"
                         "--talk=org.kde.StatusNotifierWatcher"
                         "--talk=org.freedesktop.Notifications"))))))

(define-public kiwix-desktop-sandboxed
  (sandboxed kiwix-desktop
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              ;; Downloaded archives go to the data directory.
              (writable-paths '(".config/kiwix-desktop" ".local/share/kiwix-desktop"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (user-namespaces? #t)
              (dbus-rules %portal-settings-dbus-rules))))

(define-public kodi-sandboxed
  (sandboxed kodi
             (sandbox-policy
              (read-only-paths '("Music" "Pictures" "Videos"
                                 ".cache/fontconfig"))
              (writable-paths '(".kodi"))
              (network? #t)
              ;; Built for X11 only.
              (x11? #t)
              (gpu? #t)
              (audio? #t))))

(define-public komikku-sandboxed
  (sandboxed komikku
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".local/share/komikku" ".cache/komikku"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=info.febvre.Komikku"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.freedesktop.secrets"))))))

(define-public ladybird-sandboxed
  (sandboxed ladybird
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/Ladybird" ".local/share/Ladybird"
                                ".cache/Ladybird" "Downloads"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--talk=org.freedesktop.Notifications"))))))

(define-public lagrange-sandboxed
  (sandboxed lagrange
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/lagrange" "Downloads"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules %portal-settings-dbus-rules))))

(define-public libreoffice-sandboxed
  (sandboxed libreoffice
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/libreoffice" "Documents"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (dbus-rules %portal-settings-dbus-rules))))

(define-public librewolf-sandboxed
  (sandboxed librewolf
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              ;; Profiles are in ~/.librewolf if it has any, else in ~/.config.
              (writable-paths '(".librewolf" ".config/librewolf"
                                ".cache/librewolf" "Downloads"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (camera? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       %portal-screencast-dbus-rules
                       '(;; Remote control by later launches, to open links.
                         "--own=io.gitlab.librewolf.*"
                         "--own=org.mpris.MediaPlayer2.firefox.*"
                         "--talk=org.freedesktop.Notifications"))))))

(define-public loupe-sandboxed
  (sandboxed loupe
             (sandbox-policy
              (read-only-paths '("Pictures" ".cache/fontconfig"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              ;; glycin runs its image loaders in their own sandbox.
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=org.gnome.Loupe"))))))

(define-public mpv-sandboxed
  (sandboxed mpv
             (sandbox-policy
              (read-only-paths '(".config/mpv" ".cache/fontconfig"))
              (writable-paths '(".cache/mpv" ".local/state/mpv"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t))))

(define-public mullvadbrowser-sandboxed
  (sandboxed mullvadbrowser
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".mullvad/mullvadbrowser"
                                ".cache/mullvad/mullvadbrowser" "Downloads"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (camera? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       %portal-screencast-dbus-rules
                       '(;; Remote control by later launches, to open links.
                         "--own=net.mullvad.mullvadbrowser.*"
                         "--own=org.mpris.MediaPlayer2.firefox.*"
                         "--talk=org.freedesktop.Notifications"))))))

(define-public mumble-sandboxed
  (sandboxed mumble
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/Mumble" ".local/share/Mumble"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=net.sourceforge.mumble.mumble"
                         ;; Qt appends its PID, always 2 in the sandbox.
                         "--own=org.kde.StatusNotifierItem-2-1"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.kde.StatusNotifierWatcher"))))))

(define-public nheko-sandboxed
  (sandboxed nheko
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/nheko" ".local/share/nheko"
                                ".cache/nheko" "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (camera? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       %portal-screencast-dbus-rules
                       '(;; Qt appends its PID, always 2 in the sandbox.
                         "--own=org.kde.StatusNotifierItem-2-1"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.kde.StatusNotifierWatcher"
                         "--talk=org.freedesktop.secrets"))))))

(define-public nicotine+-sandboxed
  (sandboxed nicotine+
             (sandbox-policy
              ;; Music can be shared, not changed.
              (read-only-paths '("Music" ".cache/fontconfig"))
              (writable-paths '(".config/nicotine" ".local/share/nicotine"
                                "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=org.nicotine_plus.Nicotine"
                         "--talk=org.freedesktop.Notifications"))))))

(define-public obs-sandboxed
  (sandboxed obs
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/obs-studio" "Videos"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (camera? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       %portal-screencast-dbus-rules
                       '(;; Qt appends its PID, always 2 in the sandbox.
                         "--own=org.kde.StatusNotifierItem-2-1"
                         "--talk=org.kde.StatusNotifierWatcher"))))))

(define-public obsidian-sandboxed
  (sandboxed obsidian
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              ;; Obsidian's default vault name.
              (writable-paths '(".config/obsidian" "Obsidian Vault"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (user-namespaces? #t)
              (dbus-rules %portal-settings-dbus-rules))))

(define-public okular-sandboxed
  (sandboxed okular
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".local/share/okular"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '(;; KDE appends its PID, always 2 in the sandbox.
                         "--own=org.kde.okular-2"))))))

(define-public papers-sandboxed
  (sandboxed papers
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (dbus-rules %portal-settings-dbus-rules))))

(define-public qutebrowser-sandboxed
  (sandboxed qutebrowser
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              ;; The IPC socket that hands links to the running instance.
              (writable-paths '(".config/qutebrowser" ".local/share/qutebrowser"
                                ".cache/qutebrowser" "$XDG_RUNTIME_DIR/qutebrowser"
                                "Downloads"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (camera? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       %portal-screencast-dbus-rules
                       '("--talk=org.freedesktop.Notifications"))))))

(define-public qbittorrent-sandboxed
  (sandboxed qbittorrent
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/qBittorrent" ".local/share/qBittorrent"
                                ".cache/qBittorrent" "Downloads"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '(;; Qt appends its PID, always 2 in the sandbox.
                         "--own=org.kde.StatusNotifierItem-2-1"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.kde.StatusNotifierWatcher"))))))

(define-public pidgin-sandboxed
  (sandboxed pidgin
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".purple" "Downloads"))
              (network? #t)
              ;; GTK 2 is X11 only.
              (x11? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '(;; Remote control through purple-remote.
                         "--own=im.pidgin.purple.PurpleService"
                         "--talk=org.freedesktop.Notifications"))))))

(define-public qalculate-gtk-sandboxed
  (sandboxed qalculate-gtk
             (sandbox-policy
              (read-only-paths '(".config/gtk-3.0/settings.ini"
                                 ".cache/fontconfig"))
              (writable-paths '(".config/qalculate" ".local/share/qalculate"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=io.github.Qalculate"))))))

(define-public rawtherapee-sandboxed
  (sandboxed rawtherapee
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              ;; Processing profiles are saved next to the pictures.
              (writable-paths '(".config/RawTherapee" ".cache/RawTherapee"
                                "Pictures"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (dbus-rules %portal-settings-dbus-rules))))

(define-public rhythmbox-sandboxed
  (sandboxed rhythmbox
             (sandbox-policy
              (read-only-paths '("Music" ".cache/fontconfig"))
              (writable-paths '(".local/share/rhythmbox" ".cache/rhythmbox"
                                "Podcasts"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=org.gnome.Rhythmbox3"
                         "--own=org.mpris.MediaPlayer2.rhythmbox"
                         "--talk=org.freedesktop.Notifications"))))))

(define-public signal-desktop-sandboxed
  (sandboxed signal-desktop
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/Signal" "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (camera? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       %portal-screencast-dbus-rules
                       '(;; Chromium appends its PID, always 2 in the sandbox.
                         "--own=org.freedesktop.StatusNotifierItem-2-1"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.kde.StatusNotifierWatcher"))))))

(define-public slack-desktop-sandboxed
  (sandboxed slack-desktop
             (sandbox-policy
              ;; Slack won't open its window without an os-release file.
              (read-only-paths '("/etc/os-release" ".cache/fontconfig"))
              (writable-paths '(".config/Slack" "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (camera? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       %portal-screencast-dbus-rules
                       '(;; Chromium appends its PID, always 2 in the sandbox.
                         "--own=org.freedesktop.StatusNotifierItem-2-1"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.kde.StatusNotifierWatcher"
                         ;; Sessions stay readable by the unsandboxed slack.
                         "--talk=org.freedesktop.secrets"))))))

(define-public spotifast-sandboxed
  (sandboxed spotifast
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/spotifast" ".local/state/spotifast"
                                ".cache/spotifast" "$XDG_RUNTIME_DIR/spotifast"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=org.mpris.MediaPlayer2.spotifast"
                         ;; ksni appends its PID, always 2 in the sandbox.
                         "--own=org.kde.StatusNotifierItem-2-1"
                         "--talk=org.kde.StatusNotifierWatcher"
                         "--talk=org.freedesktop.secrets"))))))

(define-public strawberry-sandboxed
  (sandboxed strawberry
             (sandbox-policy
              (read-only-paths '("Music" ".cache/fontconfig"))
              (writable-paths '(".config/strawberry" ".local/share/strawberry"
                                ".cache/strawberry"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=org.mpris.MediaPlayer2.strawberry"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.kde.StatusNotifierWatcher"))))))

(define-public telegram-desktop-sandboxed
  (sandboxed telegram-desktop
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".local/share/TelegramDesktop" "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (camera? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       %portal-screencast-dbus-rules
                       '("--own=org.telegram.desktop"
                         ;; Qt appends its PID, always 2 in the sandbox.
                         "--own=org.kde.StatusNotifierItem-2-1"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.kde.StatusNotifierWatcher"))))))

(define-public thunderbird-sandboxed
  (sandboxed thunderbird
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".thunderbird" ".cache/thunderbird" "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=org.mozilla.thunderbird.*"
                         "--talk=org.freedesktop.Notifications"))))))

(define-public tidal-hifi-sandboxed
  (sandboxed tidal-hifi
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/tidal-hifi"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=org.mpris.MediaPlayer2.tidal-hifi"
                         ;; Chromium appends its PID, always 2 in the sandbox.
                         "--own=org.freedesktop.StatusNotifierItem-2-1"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.kde.StatusNotifierWatcher"))))))

(define-public torbrowser-sandboxed
  (sandboxed torbrowser
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              ;; The profile and the state of its tor daemon.
              (writable-paths '(".tor project" ".cache/tor project"
                                "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (user-namespaces? #t)
              (dbus-rules %portal-settings-dbus-rules))))

(define-public transmission-sandboxed
  (sandboxed transmission
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/transmission" "Downloads"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=com.transmissionbt.Transmission"
                         "--talk=org.freedesktop.Notifications"))))
             #:output "gui"))

(define-public tuba-sandboxed
  (sandboxed tuba
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".cache/dev.geopjr.Tuba" "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=dev.geopjr.Tuba"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.freedesktop.secrets"))))))

(define-public ungoogled-chromium-sandboxed
  (sandboxed ungoogled-chromium
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/chromium" ".cache/chromium" "Downloads"))
              (file-arguments? #t)
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (camera? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       %portal-screencast-dbus-rules
                       '(;; Chromium appends its PID, always 2 in the sandbox.
                         "--own=org.mpris.MediaPlayer2.chromium.instance2"
                         "--talk=org.freedesktop.Notifications"
                         ;; Passwords and cookies are encrypted with a key kept here.
                         "--talk=org.freedesktop.secrets"))))))

(define-public vitrine-sandboxed
  (sandboxed vitrine
             (sandbox-policy
              (read-only-paths '(".config/vitrine" "Pictures"))
              (writable-paths '(".local/share/vitrine" ".cache/vitrine"))
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (dbus-rules %portal-open-dbus-rules))))

(define-public vlc-sandboxed
  (sandboxed vlc
             (sandbox-policy
              (read-only-paths '("Music" "Videos" ".cache/fontconfig"))
              (writable-paths '(".config/vlc" ".local/share/vlc" ".cache/vlc"))
              (file-arguments? #t)
              ;; The Qt interface is X11 only.
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=org.mpris.MediaPlayer2.vlc"))))))

(define-public xournalpp-sandboxed
  (sandboxed xournalpp
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/xournalpp" ".cache/xournalpp"
                                ".local/state/xournalpp" "Documents"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '("--own=com.github.xournalpp.xournalpp"))))))

(define-public zathura-sandboxed
  (sandboxed zathura
             (sandbox-policy
              (read-only-paths '(".config/zathura" ".cache/fontconfig"))
              (writable-paths '(".local/share/zathura"))
              (file-arguments? #t)
              (wayland? #t)
              (x11? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '(;; zathura appends its PID, always 2 in the sandbox.
                         "--own=org.pwmt.zathura.PID-2"))))))

(define-public zoom-sandboxed
  (sandboxed zoom
             (sandbox-policy
              (read-only-paths '(".config/zoomus.conf" ".cache/fontconfig"))
              (writable-paths '(".zoom" ".cache/zoom" "Downloads"))
              (network? #t)
              ;; The Wayland platform plugin doesn't load.
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (camera? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       %portal-screencast-dbus-rules
                       '("--talk=org.freedesktop.Notifications"))))))

(define-public zotero-sandboxed
  (sandboxed zotero
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".zotero" ".cache/zotero" "Zotero" "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (dbus-rules %portal-settings-dbus-rules))))

(define-public zulip-desktop-sandboxed
  (sandboxed zulip-desktop
             (sandbox-policy
              (read-only-paths '(".cache/fontconfig"))
              (writable-paths '(".config/Zulip" "Downloads"))
              (network? #t)
              (wayland? #t)
              (x11? #t)
              (gpu? #t)
              (audio? #t)
              (user-namespaces? #t)
              (dbus-rules
               (append %portal-settings-dbus-rules
                       '(;; Chromium appends its PID, always 2 in the sandbox.
                         "--own=org.freedesktop.StatusNotifierItem-2-1"
                         "--talk=org.freedesktop.Notifications"
                         "--talk=org.kde.StatusNotifierWatcher"))))))
