#!/usr/bin/env bash
#
# Check for newer versions of packages in px/packages/
# Requires: curl, jq
# --tsv prints outdated, manual-check and failed rows to stdout as
# package, current, latest, kind (outdated|manual|error), url; the report goes to stderr.
# Exits non-zero only when every lookup failed.
# Optional: GITHUB_TOKEN env var for higher API rate limits

set -euo pipefail

RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[0;33m'
NC='\033[0m'

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PKG_DIR="$SCRIPT_DIR/../px/packages"

if [ "${1:-}" = "--tsv" ]; then
    exec 3>&1 1>&2
else
    exec 3>/dev/null
fi

if [ -z "${GITHUB_TOKEN:-}" ] && command -v gh &>/dev/null; then
    GITHUB_TOKEN=$(gh auth token 2>/dev/null || true)
fi

RESULTS=$(mktemp -d)
trap 'rm -rf "$RESULTS"' EXIT
slots=0
crates=()

fetch() {
    curl -sfL --max-time 30 "$@"
}

gh_api() {
    if [ -n "${GITHUB_TOKEN:-}" ]; then
        # Read from a file descriptor so the token stays out of ps
        fetch -H @<(printf 'Authorization: token %s\n' "$GITHUB_TOKEN") "$1"
    else
        fetch "$1"
    fi
}

# Strip common tag prefixes
strip_tag() {
    local tag="$1"
    # Scoped tags like "@biomejs/biome@2.4.16" -> "2.4.16"
    tag="${tag##*@}"
    tag="${tag#release/}"
    tag="${tag#bun-v}"
    tag="${tag#rust-v}"
    tag="${tag#V}"
    tag="${tag#v}"
    tag="${tag#M}"
    tag="${tag#.}"
    # Strip package-name prefix (e.g., "qxkb-0.5.2" -> "0.5.2")
    if [[ "$tag" =~ ^[a-zA-Z_]+-([0-9].*)$ ]]; then
        tag="${BASH_REMATCH[1]}"
    fi
    echo "$tag"
}

# Newest stable version among the tags on stdin, optionally of one major version
newest() {
    # tpm2-tss publishes signed duplicates of its tags as "<version>s"
    while read -r t; do strip_tag "$t"; done \
        | grep -E "^${1:-[0-9]+}(\.|\$)" \
        | grep -viE 'alpha|beta|[^a-z](rc|pre)|[0-9]s$' \
        | sort -V | tail -1
}

gh_latest() {
    gh_api "https://api.github.com/repos/$1/releases/latest" | jq -r '.tag_name // empty' | newest
}

# For repos without releases, or whose /releases/latest isn't the newest version
gh_latest_semver() {
    local repo="$1" major="${2:-}" releases
    releases=$(gh_api "https://api.github.com/repos/$repo/releases?per_page=100") || return 1
    jq -r '.[] | select(.draft or .prerelease | not) | .tag_name' <<<"$releases" | newest "$major" \
        || gh_api "https://api.github.com/repos/$repo/tags?per_page=100" | jq -r '.[].name' | newest "$major"
}

# The package version writes upstream's 1.4.0+2 as 1.4.0-2
ghostty_latest() {
    gh_latest "dariogriffo/ghostty-debian" | tr + -
}

crate_latest() {
    # crates.io allows crawlers one request per second
    sleep 1 &
    fetch -A "panther channel package updates (codeberg.org/gofranz/panther)" \
        "https://crates.io/api/v1/crates/$1" | jq -r '.crate.max_stable_version // empty'
    wait
}

npm_latest() {
    fetch "https://registry.npmjs.org/$1/latest" | jq -r '.version // empty'
}

pypi_latest() {
    fetch "https://pypi.org/pypi/$1/json" | jq -r '.info.version // empty'
}

# Fetch latest version from a Debian-style apt repo's Packages index
apt_latest() {
    local packages_url="$1" apt_pkg="$2"
    fetch "$packages_url" \
        | awk -v pkg="$apt_pkg" \
            '/^Package: / { p = ($2 == pkg) } p && /^Version: /{ print $2 }' \
        | newest
}

# Newest match of a Perl regex on one or more pages
page_latest() {
    local pattern="$1"
    shift
    fetch "$@" | grep -aoP "$pattern" | newest
}

# Fetch latest Google Cloud CLI version from the rapid channel manifest
gcloud_latest() {
    fetch "https://dl.google.com/dl/cloudsdk/channels/rapid/components-2.json" \
        | jq -r '.version // empty'
}

# Fetch the current version of a Mozilla product from product-details
mozilla_latest() {
    local key="$1" product="$2"
    fetch "https://product-details.mozilla.org/1.0/${product}_versions.json" \
        | jq -r --arg k "$key" '.[$k] // empty'
}

gradle_latest() {
    fetch "https://services.gradle.org/versions/all" \
        | jq -r '.[] | select(.final and (.broken | not)) | .version' | newest "$1"
}

hackage_latest() {
    fetch -H "Accept: application/json" "https://hackage.haskell.org/package/$1/preferred" \
        | jq -r '."normal-version"[]' | newest
}

cursor_latest() {
    local current="$1" update
    update=$(fetch "https://api2.cursor.sh/updates/api/update/linux-x64/cursor/$current/stable") || return 1
    # An empty reply (HTTP 204) means the version is current
    if [ -z "$update" ]; then
        echo "$current"
    else
        jq -r '.version // empty' <<<"$update"
    fi
}

url_exists() {
    fetch -I -o /dev/null "${1/VERSION/$2}"
}

# For hosts without an index: walk upward from the packaged version
walk_latest() {
    local url="$1" latest="$2" major minor patch next
    url_exists "$url" "$latest" || return 1
    while true; do
        IFS=. read -r major minor patch <<<"$latest"
        for next in "$major.$minor.$((patch + 1))" "$major.$((minor + 1)).0" "$((major + 1)).0.0"; do
            if url_exists "$url" "$next"; then
                latest="$next"
                continue 2
            fi
        done
        break
    done
    echo "$latest"
}

# The Autofirma Linux builds sit behind unversioned URLs that are replaced in
# place, so the download page is the only place their version is published.
# Windows, Linux and macOS each move on their own schedule; take the number
# from the "Para Linux" section.
autofirma_latest() {
    fetch "https://firmaelectronica.gob.es/Home/Descargas.html" \
        | tr '<' '\n' | sed 's/^[^>]*>//' | tr -s ' \t\n' ' ' \
        | grep -oE 'Para Linux Versi[^ ]+ [0-9]+(\.[0-9]+)+' \
        | grep -oE '[0-9]+(\.[0-9]+)+' | head -1
}

# /releases is sorted by date, which puts backports and GNOME's alphas first
gitlab_latest() {
    local project_id="$1" host="$2"
    fetch "https://$host/api/v4/projects/$project_id/repository/tags?per_page=100" \
        | jq -r '.[].name' | newest
}

gh_head() {
    gh_api "https://api.github.com/repos/$1/commits?per_page=1&$2" | jq -r '.[0].sha // empty'
}

# Head commit from a GitLab or Forgejo commits API
forge_head() {
    fetch "$1" | jq -r '.[0] | .id // .sha // empty'
}

# Extract package version from .scm file (match name exactly via the (name "...") field)
pkg_version() {
    local pkg="$1"
    local ver var
    # Gather quoted literal versions from every definition of this package: the
    # named one, any version-suffixed variants that inherit it (foo-0.6, foo-0.9)
    # and the bare inheriting default. Report the NEWEST, not the first found.
    ver=$( {
        grep -A5 "(name \"$pkg\")" "$PKG_DIR"/*.scm 2>/dev/null
        grep -A10 -hE "^\(define-public ${pkg}(\$|-[0-9])" "$PKG_DIR"/*.scm 2>/dev/null
    } | grep -oP '\(version (\(git-version )?"\K[^"]+' | sort -V | tail -1) || true
    [ -n "$ver" ] && { echo "$ver"; return; }

    # Let-bound version: (let ((version "X.Y.Z")) ... (version version))
    ver=$(grep -B10 "(name \"$pkg\")" "$PKG_DIR"/*.scm 2>/dev/null \
        | grep -oP '\(version "\K[^"]+' | head -1) || true
    [ -n "$ver" ] && { echo "$ver"; return; }

    # Variable-bound version: (version some-var) with (define some-var "X.Y.Z").
    # Covers both %-prefixed and plain identifiers (e.g. bichon-version).
    var=$( {
        grep -A5 "(name \"$pkg\")" "$PKG_DIR"/*.scm 2>/dev/null
        grep -A5 -h "^(define-public $pkg\$" "$PKG_DIR"/*.scm 2>/dev/null
    } | grep -oP '\(version \K[^")[:space:]]+' | grep -vx version | head -1) || true
    if [ -n "$var" ]; then
        ver=$(grep -hE "^\(define $var " "$PKG_DIR"/*.scm 2>/dev/null \
            | grep -oP "\\(define \\S+ \"\\K[^\"]+" | head -1) || true
    fi
    echo "$ver"
}

pkg_commit() {
    grep -A12 -hE "^\(define(-public)? $1(/|\$)" "$PKG_DIR"/*.scm \
        | grep -oP '"\K[0-9a-f]{40}(?=")' | head -1 || true
}

result() {
    local IFS=$'\t'
    echo "$*"
}

# Compare a package with the version or commit printed by the given command
lookup() {
    local pkg="$1" current="$2" latest kind
    shift 2
    if [ -z "$current" ]; then
        result missing "$pkg"
        return
    fi
    latest=$("$@" 2>/dev/null) || latest=""
    if [ -z "$latest" ]; then
        kind=error
    elif [ "${current#v}" = "${latest#v}" ]; then
        kind=ok
    # Commits have no order, so any other commit counts as newer
    elif [[ ! "$latest" =~ ^[0-9a-f]{40}$ ]] \
        && [ "$(printf '%s\n' "${current#v}" "${latest#v}" | sort -V | tail -1)" = "${current#v}" ]; then
        kind=ahead
    else
        kind=outdated
    fi
    result "$kind" "$pkg" "$current" "$latest"
}

lookup_version() {
    local pkg="$1"
    shift
    lookup "$pkg" "$(pkg_version "$pkg")" "$@"
}

lookup_commit() {
    local pkg="$1"
    shift
    lookup "$pkg" "$(pkg_commit "$pkg")" "$@"
}

manual_row() {
    local pkg="$1" url="$2" current
    current=$(pkg_version "$pkg")
    if [ -z "$current" ]; then
        result missing "$pkg"
    else
        result manual "$pkg" "$current" "$url"
    fi
}

lookup_crates() {
    local slot pkg crate
    while read -r slot pkg crate; do
        lookup_version "$pkg" crate_latest "$crate" >"$RESULTS/$slot"
    done
}

# Run a command in the background; numbered result files keep the report in order
spawn() {
    while [ "$(jobs -rp | wc -l)" -ge 16 ]; do
        wait -n || true
    done
    slots=$((slots + 1))
    "$@" >"$RESULTS/$slots" &
}

section() { spawn result section "$1"; }
check() { spawn lookup_version "$@"; }
check_commit() { spawn lookup_commit "$@"; }
manual() { spawn manual_row "$@"; }

gh_release() { check "$2" gh_latest "$1"; }
gh_release_semver() { check "$2" gh_latest_semver "$1" "${3:-}"; }
gh_commit() { check_commit "$2" gh_head "$1" "${3:-}"; }
npm_release() { check "${2:-$1}" npm_latest "$1"; }
pypi_release() { check "$2" pypi_latest "$1"; }
apt_release() { check "${3:-$2}" apt_latest "$1" "$2"; }
gitlab_release() { check "$2" gitlab_latest "$1" "${3:-gitlab.com}"; }
mozilla_release() { check "${3:-$2}" mozilla_latest "$1" "$2"; }
page_release() { check "$1" page_latest "${@:2}"; }
walk_release() { check "$1" walk_latest "$2" "$(pkg_version "$1")"; }

crate_release() {
    slots=$((slots + 1))
    crates+=("$slots ${2:-$1} $1")
}

echo "Checking package versions..."

# --- Binary Downloads (GitHub) ---
section "Binary Downloads (GitHub):"
gh_release "cli/cli" "gh"
gh_release "gitbutlerapp/gitbutler" "gitbutler"
gh_release "ollama/ollama" "ollama"
gh_release "pnpm/pnpm" "pnpm"
gh_release "yarnpkg/yarn" "yarn"
gh_release "oven-sh/bun" "bun"
gh_release "zed-industries/zed" "zed"
gh_release "ActivityWatch/activitywatch" "activitywatch"
gh_release "CyberTimon/RapidRAW" "rapidraw"
gh_release "AppFlowy-IO/AppFlowy" "appflowy"
gh_release "rustdesk/rustdesk" "rustdesk"
gh_release "Mastermindzh/tidal-hifi" "tidal-hifi"
gh_release "dbeaver/dbeaver" "dbeaver"
gh_release "openai/codex" "codex"
gh_release "wakatime/wakatime-cli" "wakatime-cli"
gh_release "bluetuith-org/bluetuith" "bluetuith"
gh_release "slackhq/nebula" "nebula"
gh_release "v2fly/v2ray-core" "v2ray"
gh_release "XTLS/Xray-core" "xray-core"
gh_release "Alex313031/thorium" "thorium-browser"
gh_release "iotaledger/iota" "iota"
gh_release "vicinaehq/vicinae" "vicinae"
gh_release "googleworkspace/cli" "google-workspace-cli"
gh_release "stripe/stripe-cli" "stripe-cli"
gh_release "usebruno/bruno" "bruno"
apt_release "https://persistent.oaistatic.com/codex-app-prod/linux/deb/dists/stable/main/binary-amd64/Packages" "chatgpt"
apt_release "https://packagecloud.io/slacktechnologies/slack/debian/dists/jessie/main/binary-amd64/Packages" "slack-desktop"
# /releases/latest is often an android/ tag.
gh_release_semver "mullvad/mullvadvpn-app" "mullvad-vpn-desktop"
gh_release "shiftkey/desktop" "github-desktop"
gh_release "reviu-dev/reviu" "reviu"
gh_release "MaplePrivacyLabs/Maple" "maple"
gh_release "anomalyco/opencode" "opencode"
gh_release "stablyai/orca" "orca-ide"
check "ghostty" ghostty_latest

# --- Source Builds (GitHub) ---
section "Source Builds (GitHub):"
gh_release "tailscale/tailscale" "tailscale"
gh_release "ivpn/desktop-app" "ivpn"
gh_release "squidowl/halloy" "halloy"
gh_release "albertlauncher/albert" "albert-launcher"
gh_release "raphamorim/rio" "rio"
gh_release "maximbaz/wluma" "wluma"
gh_release "orhun/binsider" "binsider"
gh_release "Canop/broot" "broot"
gh_release "terrastruct/d2" "d2"
gh_release "google/osv-scanner" "osv-scanner"
gh_release "franzos/tku" "tku"
gh_release "avivsinai/bitbucket-cli" "bitbucket-cli"
gh_release "git-cola/git-cola" "git-cola"
gh_release "microsoft/edit" "edit"
gh_release "flowsurface-rs/flowsurface" "flowsurface"
gh_release "JakeStanger/ironbar" "ironbar"
gh_release "hecrj/icebreaker" "icebreaker"
gh_release "tsujan/FeatherPad" "featherpad"
gh_release "libvips/vipsdisp" "vipsdisp"
gh_release "wcbonner/GoveeBTTempLogger" "goveebttemplogger"
gh_release "sn99/nothing-linux" "nothing-linux"
gh_release "zed-industries/package-version-server" "package-version-server"
gh_release "wakatime/zed-wakatime" "wakatime-ls"
gh_release "syncthing/syncthing" "syncthing"
gh_release "Martchus/syncthingtray" "syncthingtray"
gh_release_semver "pvanek/qlipper" "qlipper"
gh_release "Martchus/cpp-utilities" "cpputilities"
gh_release "Martchus/qtforkawesome" "qtforkawesome"
gh_release "Martchus/qtutilities" "qtutilities"
gh_release "nayuki/QR-Code-generator" "qr-code-generator"
gh_release "SRombauts/SQLiteCpp" "sqlitecpp"
gh_release "libcpr/cpr" "cpr"
gh_release_semver "mrtazz/restclient-cpp" "restclient-cpp"
gh_release_semver "capnproto/pycapnp" "python-pycapnp"
gh_release "TamtamHero/fw-fanctrl" "fw-fanctrl"
gh_release_semver "tpm2-software/tpm2-tss" "tpm2-tss"
gh_release "tpm2-software/tpm2-tss-engine" "tpm2-tss-engine"
gh_release "tpm2-software/tpm2-abrmd" "tpm2-abrmd"
gh_release "tpm2-software/tpm2-pkcs11" "tpm2-pkcs11"
gh_release_semver "acshk/acsccid" "acsccid"
gh_release "kaii-lb/overskride" "overskride"
gh_release "strawberrymusicplayer/strawberry" "strawberry"
gh_release "flxzt/rnote" "rnote"
gh_release "SeaDve/Kooha" "kooha"
gh_release "thesofproject/sof-bin" "sof-bin"
gh_release_semver "Tarsnap/tarsnap" "tarsnap"
gh_release "franzos/podman-healthcheckd" "podman-healthcheckd"
gh_release "litehtml/litehtml" "litehtml"
gh_release "socketio/socket.io-client-cpp" "cpp-socketio-client"
gh_release "snwh/paper-icon-theme" "paper-icon-theme"
gh_release_semver "thegala/qxkb" "qxkb"
gh_release_semver "ForkAwesome/Fork-Awesome" "fork-awesome"
gh_release "getsentry/sentry-native" "sentry-native"
gh_release "Rikorose/DeepFilterNet" "deepfilternet-ladspa"
gh_release "franzos/jota" "jota"
gh_release "franzos/arbtt-capture-wl" "arbtt-capture-wl"
gh_release "franzos/vatic" "vatic"
gh_release "franzos/vpnmux" "vpnmux"
gh_release "FastFlowLM/FastFlowLM" "fastflowlm"
gh_release "importantimport/hatsu" "hatsu"
gh_release_semver "amd/xdna-driver" "xrt-plugin-amdxdna"
gh_release "Jmgr/actiona" "actiona"
gh_release "Huluti/Curtail" "curtail"
gh_release "jesseduffield/lazydocker" "lazydocker"
gh_release_semver "containers/podman-tui" "podman-tui"
gh_release "marhkb/pods" "pods"
gh_release "ankitpokhrel/jira-cli" "jira-cli"
gh_release "Qalculate/libqalculate" "libqalculate"
gh_release "Qalculate/qalculate-gtk" "qalculate-gtk"
# noctalia-4 (Quickshell-based) and noctalia-5 (from-scratch rewrite) are
# both tagged in the same upstream repo (renamed from noctalia-shell to
# noctalia), so /releases/latest always resolves to the newest v5 tag.
# Filter by major-version line instead of trusting "latest".
gh_release_semver "noctalia-dev/noctalia" "noctalia-4" "4"
gh_release_semver "noctalia-dev/noctalia" "noctalia-5" "5"
gh_release_semver "franzos/mouse-debounce" "mouse-debounce"
gh_release "vladest/googlemaps" "qt-location-plugin-googlemap"
gh_release_semver "tastytea/mastodonpp" "mastodonpp"
gh_release "franzos/shelf" "shelf"
gh_release "franzos/guix-install" "guix-install"
gh_release "rustmailer/bichon" "bichon"
gh_release "peteonrails/voxtype" "voxtype"
gh_release "firecat53/networkmanager-dmenu" "networkmanager-dmenu"
gh_release "opentofu/opentofu" "opentofu"
gh_release "franzos/guix-rs" "guix-gui"
gh_release "djlint/djLint" "djlint"
gh_release "biomejs/biome" "biome"
gh_release "franzos/forseti" "forseti"
gh_release "franzos/forseti" "forseti-unix"
gh_release "ory/hydra" "ory-hydra"
gh_release "ory/kratos" "ory-kratos"
gh_release "cilium/ebpf" "go-github-com-cilium-ebpf"
gh_release "keycloak/keycloak" "keycloak"
gh_release "ossf/scorecard" "scorecard"
gh_release "rust-lang/mdBook" "mdbook"
gh_release_semver "LizardByte/Sunshine" "sunshine"
gh_release "any1/wayvnc" "wayvnc"
gh_release "any1/neatvnc" "neatvnc"
gh_release "any1/aml" "aml"
gh_release "crmne/spotifast" "spotifast"
gh_release "keepassxreboot/keepassxc" "keepassxc"
gh_release "mitmproxy/mitmproxy" "mitmproxy"
gh_release "franzos/vitrine" "vitrine"
gh_release "microsoft/onnxruntime" "onnxruntime"
gh_release "GrapheneOS/hardened_malloc" "hardened-malloc"
# strongswan-ikev1 inherits this version.
gh_release "strongswan/strongswan" "strongswan"
gh_release "hfg-gmuend/openmoji" "font-openmoji"
gh_release "danielrobbins/keychain" "keychain"
gh_release "inotify-tools/inotify-tools" "inotify-tools"
gh_release "LadybirdBrowser/ladybird" "ladybird"
gh_release "duxlabs-dev/dux-shell" "dux-shell"
# hunspell-dict-en and -en-us take their version from scowl-hunspell-dictionary.
spawn lookup "hunspell-dict-en" \
    "$(grep -A4 '^(define (scowl-hunspell-dictionary' "$PKG_DIR/document.scm" | grep -oP '\(version "\K[^"]+')" \
    gh_latest "en-wl/wordlist"

# --- Crates.io ---
section "Crates.io:"
crate_release "himalaya"
crate_release "jj-cli" "jj-vcs"
crate_release "keifu"
crate_release "oculante"
crate_release "oha"
crate_release "sniffnet"
crate_release "envstash"
crate_release "netavark"
crate_release "aardvark-dns"
crate_release "crunch-app" "crunch"
crate_release "cargo-sweep"
crate_release "cargo-deny"
crate_release "virtiofsd"
printf '%s\n' "${crates[@]}" | lookup_crates &

# --- Other APIs (npm, PyPI, GitLab, vendor sites) ---
section "Other APIs:"
gh_release_semver "microsoft/vscode" "vscode"
npm_release "@anthropic-ai/claude-code" "claude-code"
pypi_release "mail-parser" "python-mail-parser"
pypi_release "ckcc-protocol" "python-ckcc-protocol"
gitlab_release "250833" "gitlab-runner"
gitlab_release "20101" "papers" "gitlab.gnome.org"
gitlab_release "25974" "libmks" "gitlab.gnome.org"
gitlab_release "23104371" "darkman"
gitlab_release "4484878" "apparmor"
gitlab_release "pipewire%2Frtkit" "rtkit" "gitlab.freedesktop.org"
check "google-cloud-cli" gcloud_latest
mozilla_release "LATEST_THUNDERBIRD_VERSION" "thunderbird"
apt_release "https://ngrok-agent.s3.amazonaws.com/dists/bookworm/main/binary-amd64/Packages" "ngrok"
apt_release "https://downloads.claude.ai/claude-desktop/apt/stable/dists/stable/main/binary-amd64/Packages" "claude-desktop"
check "cursor" cursor_latest "$(pkg_version "cursor")"
check "gradle-8" gradle_latest "8"
check "gradle-7" gradle_latest "7"
check "arbtt" hackage_latest "arbtt"
check "autofirma" autofirma_latest
walk_release "dnclient" "https://dl.defined.net/stable/binaries/dnclient/vVERSION/linux/amd64/dnclient"
walk_release "cpp-webrtc" "https://source.pantherx.org/webrtc-cpp_vVERSION.tgz"
walk_release "guix-tools" "https://source.pantherx.org/guix-tools_vVERSION.tgz"
# The download links are prerendered on either page, varying between requests.
page_release "antigravity" 'antigravity-hub/\K[0-9][^/"]+(?=/linux-x64)' \
    "https://antigravity.google/download" "https://antigravity.google/download/linux"
page_release "monit" 'monit-\K[0-9.]+(?=\.tar\.gz)' "https://mmonit.com/monit/dist/"
page_release "bluez" 'bluez-\K[0-9.]+(?=\.tar\.xz)' "https://mirrors.edge.kernel.org/pub/linux/bluetooth/"
page_release "usbutils" 'usbutils-\K[0-9.]+(?=\.tar\.xz)' "https://mirrors.edge.kernel.org/pub/linux/utils/usb/usbutils/"
page_release "iw" 'iw-\K[0-9.]+(?=\.tar\.xz)' "https://mirrors.edge.kernel.org/pub/software/network/iw/"
page_release "net-tools" 'net-tools-\K[0-9.]+(?=\.tar\.xz)' "https://sourceforge.net/projects/net-tools/rss?path=/"
# The page announces versions before their download exists.
page_release "bitwig-studio" 'Bitwig%20Studio/\K[0-9.]+(?=/)' "https://www.bitwig.com/download/"
page_release "gitkraken" 'Version \K[0-9]+\.[0-9]+\.[0-9]+' "https://help.gitkraken.com/gitkraken-desktop/current/"
page_release "chkrootkit" 'chkrootkit \K[0-9.]+[a-z]?(?= is now available)' "https://www.chkrootkit.org/"
page_release "radicle-desktop" 'radicle-desktop_\K[0-9.]+(?=_amd64\.deb)' "https://files.radicle.dev/apt/pool/main/r/radicle-desktop/"
page_release "unicode-emoji" '(?i)final data files for .*version \K[0-9]+\.[0-9]+' "https://www.unicode.org/Public/emoji/latest/ReadMe.txt"

# --- Git-Pinned (pinned commit against the branch head) ---
section "Git-Pinned:"
gh_commit "noctalia-dev/noctalia-qs" "noctalia-qs"
gh_commit "litehtml/litebrowser-linux" "litebrowser"
gh_commit "franzos/opensnitch" "opensnitch-daemon"
gh_commit "woelper/oculante" "oculante-next" "sha=oculante-next"
gh_commit "FrameworkComputer/linux-docs" "easyeffects-presets-framework" "path=easy-effects"
check_commit "libmks-next" forge_head "https://gitlab.gnome.org/api/v4/projects/GNOME%2Flibmks/repository/commits?per_page=1"
check_commit "ectool" forge_head "https://git.howett.net/api/v1/repos/DHowett/ectool/commits?limit=1"

# --- Manual Check Required ---
# These packages don't have a clean API for version lookup
section "Manual Check Required:"
manual "xrt"             "https://github.com/Xilinx/XRT/releases"
manual "metasploit-framework" "https://github.com/rapid7/metasploit-framework/tags (commit-pinned)"
manual "libguix-polkit"  "https://github.com/franzos/guix-rs/commits/master/polkit (own version number)"

wait

# --- Report ---
checked=0
outdated=0
errors=0
worked=0

tsv() {
    printf '%s\t%s\t%s\t%s\t%s\n' "$@" >&3
}

for ((slot = 1; slot <= slots; slot++)); do
    IFS=$'\t' read -r kind name current detail <"$RESULTS/$slot"
    if [ "$kind" = section ]; then
        printf '\n%s\n' "$name"
        continue
    fi
    checked=$((checked + 1))
    case "$kind" in
        ok)
            worked=$((worked + 1))
            color=$GREEN text=$current
            ;;
        ahead)
            worked=$((worked + 1))
            color=$GREEN text="$current (ahead of $detail)"
            ;;
        outdated)
            worked=$((worked + 1))
            outdated=$((outdated + 1))
            color=$RED text="$current -> $detail"
            # The overnight updater acts on outdated rows and must not move git pins
            if [[ "$detail" =~ ^[0-9a-f]{40}$ ]]; then kind=manual; fi
            tsv "$name" "$current" "$detail" "$kind" ""
            ;;
        manual)
            color=$YELLOW text=$(printf '%-14s %s' "$current" "$detail")
            tsv "$name" "$current" "" manual "$detail"
            ;;
        error)
            errors=$((errors + 1))
            color=$YELLOW text="$current -> ???"
            tsv "$name" "$current" "" error ""
            ;;
        missing)
            errors=$((errors + 1))
            color=$YELLOW text="WARNING: no version found in px/packages"
            tsv "$name" "" "" error ""
            ;;
    esac
    printf '  %b%-30s %s%b\n' "$color" "$name" "$text" "$NC"
done

# --- Summary ---
echo ""
echo "---"
echo "Checked: $checked | Outdated: $outdated | Errors: $errors"
[ "$worked" -gt 0 ]
