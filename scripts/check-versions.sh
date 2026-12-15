#!/usr/bin/env bash
#
# Check for newer versions of packages in px/packages/
# Requires: curl, jq
# --tsv prints outdated and manual-check rows to stdout as
# package, current, latest, kind (outdated|manual), url; the report goes to stderr.
# Optional: GITHUB_TOKEN env var for higher API rate limits

set -euo pipefail

RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[0;33m'
NC='\033[0m'

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PKG_DIR="$SCRIPT_DIR/../px/packages"

outdated=0
checked=0
errors=0

TSV=0
if [ "${1:-}" = "--tsv" ]; then
    TSV=1
    exec 3>&1 1>&2
fi

if [ -z "${GITHUB_TOKEN:-}" ] && command -v gh &>/dev/null; then
    GITHUB_TOKEN=$(gh auth token 2>/dev/null || true)
fi

gh_api() {
    local url="$1"
    if [ -n "${GITHUB_TOKEN:-}" ]; then
        curl -sfL -H "Authorization: token $GITHUB_TOKEN" "$url"
    else
        curl -sfL "$url"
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

# Fetch latest GitHub release tag; falls back to latest tag if no release
gh_latest() {
    local repo="$1"
    local tag
    # Try releases first
    tag=$(gh_api "https://api.github.com/repos/$repo/releases/latest" \
        | jq -r '.tag_name // empty' 2>/dev/null)
    # Fall back to latest tag
    if [ -z "$tag" ]; then
        tag=$(gh_api "https://api.github.com/repos/$repo/tags?per_page=1" \
            | jq -r '.[0].name // empty' 2>/dev/null)
    fi
    [ -z "$tag" ] && return 1
    strip_tag "$tag"
}

# Fetch latest tag by version sort (for repos with unreliable /releases/latest)
gh_latest_semver() {
    local repo="$1"
    gh_api "https://api.github.com/repos/$repo/tags?per_page=50" \
        | jq -r '.[].name // empty' 2>/dev/null \
        | while read -r t; do strip_tag "$t"; done \
        | grep -E '^[0-9]+\.' \
        | sort -V | tail -1
}

# Fetch latest tag matching a specific major-version line (for repos that host
# multiple actively-tagged major lines at once, e.g. a v4 stable + v5 beta).
gh_latest_semver_prefix() {
    local repo="$1" major="$2"
    gh_api "https://api.github.com/repos/$repo/tags?per_page=100" \
        | jq -r '.[].name // empty' 2>/dev/null \
        | while read -r t; do strip_tag "$t"; done \
        | grep -E "^${major}\." \
        | sort -V | tail -1
}

# Fetch latest crate version
crate_latest() {
    local crate="$1"
    curl -sf -A "panther channel package updates (codeberg.org/gofranz/panther)" \
        "https://crates.io/api/v1/crates/$crate" \
        | jq -r '.crate.newest_version // empty' 2>/dev/null || return 1
}

# Fetch latest npm package version
npm_latest() {
    local pkg="$1"
    curl -sf "https://registry.npmjs.org/$pkg/latest" \
        | jq -r '.version // empty' 2>/dev/null || return 1
}

# Fetch latest Forgejo (Codeberg) release tag; falls back to latest tag if no release
forgejo_latest() {
    local repo="$1"
    local host="${2:-codeberg.org}"
    local tag
    tag=$(curl -sfL "https://$host/api/v1/repos/$repo/releases/latest" \
        | jq -r '.tag_name // empty' 2>/dev/null) || tag=""
    if [ -z "$tag" ]; then
        tag=$(curl -sfL "https://$host/api/v1/repos/$repo/tags?limit=1" \
            | jq -r '.[0].name // empty' 2>/dev/null) || tag=""
    fi
    [ -z "$tag" ] && return 1
    strip_tag "$tag"
}

# Fetch latest version from a Debian-style apt repo's Packages index
apt_latest() {
    local packages_url="$1" apt_pkg="$2"
    curl -sfL "$packages_url" \
        | awk -v pkg="$apt_pkg" \
            '/^Package: / { p = ($2 == pkg) } p && /^Version: /{ print $2 }' \
        | sort -V | tail -1
}

# Fetch latest Google Cloud CLI version from the rapid channel manifest
gcloud_latest() {
    curl -sfL "https://dl.google.com/dl/cloudsdk/channels/rapid/components-2.json" \
        | jq -r '.version // empty' 2>/dev/null
}

# Fetch the current version of a Mozilla product from product-details
mozilla_latest() {
    local key="$1" product="$2"
    curl -sfL "https://product-details.mozilla.org/1.0/${product}_versions.json" \
        | jq -r --arg k "$key" '.[$k] // empty' 2>/dev/null
}

# ngrok has no version API, but its APT repository indexes every release and
# is the source the package fetches from, so read the versions from there.
ngrok_latest() {
    curl -sfL "https://ngrok-agent.s3.amazonaws.com/dists/bookworm/main/binary-amd64/Packages" \
        | awk '/^Version: /{ print $2 }' \
        | sort -V | tail -1
}

# Defined Networking publishes neither an index nor a changelog, but every
# release stays at a predictable URL, so walk upward from the packaged version.
dnclient_url() {
    echo "https://dl.defined.net/stable/binaries/dnclient/v$1/linux/amd64/dnclient"
}

dnclient_latest() {
    local current="$1"
    local major minor patch latest
    IFS=. read -r major minor patch <<<"$current"
    latest="$current"
    while curl -sfI -o /dev/null "$(dnclient_url "$major.$minor.$((patch + 1))")"; do
        patch=$((patch + 1))
        latest="$major.$minor.$patch"
    done
    while curl -sfI -o /dev/null "$(dnclient_url "$major.$((minor + 1)).0")"; do
        minor=$((minor + 1))
        patch=0
        latest="$major.$minor.0"
        while curl -sfI -o /dev/null "$(dnclient_url "$major.$minor.$((patch + 1))")"; do
            patch=$((patch + 1))
            latest="$major.$minor.$patch"
        done
    done
    if curl -sfI -o /dev/null "$(dnclient_url "$((major + 1)).0.0")"; then
        latest="$((major + 1)).0.0"
    fi
    echo "$latest"
}

# The Autofirma Linux builds sit behind unversioned URLs that are replaced in
# place, so the download page is the only place their version is published.
# Windows, Linux and macOS each move on their own schedule; take the number
# from the "Para Linux" section.
autofirma_latest() {
    curl -sfL "https://firmaelectronica.gob.es/Home/Descargas.html" \
        | tr '<' '\n' | sed 's/^[^>]*>//' | tr -s ' \t\n' ' ' \
        | grep -oE 'Para Linux Versi[^ ]+ [0-9]+(\.[0-9]+)+' \
        | grep -oE '[0-9]+(\.[0-9]+)+' | head -1
}

# Fetch latest GitLab release tag; falls back to latest tag if no release
gitlab_latest() {
    local project_id="$1"
    local host="${2:-gitlab.com}"
    local tag
    tag=$(curl -sfL "https://$host/api/v4/projects/$project_id/releases" \
        | jq -r '.[0].tag_name // empty' 2>/dev/null) || tag=""
    # Fall back to latest tag
    if [ -z "$tag" ]; then
        tag=$(curl -sfL "https://$host/api/v4/projects/$project_id/repository/tags?per_page=1" \
            | jq -r '.[0].name // empty' 2>/dev/null) || tag=""
    fi
    [ -z "$tag" ] && return 1
    strip_tag "$tag"
}

# Latest stable GitLab tag by version sort, skipping pre-releases (GNOME tags
# 51.alpha and 51.beta long before 51.0 exists, and those win /releases).
gitlab_latest_stable() {
    local project_id="$1"
    local host="${2:-gitlab.com}"
    curl -sfL "https://$host/api/v4/projects/$project_id/repository/tags?per_page=100" \
        | jq -r '.[].name // empty' 2>/dev/null \
        | while read -r t; do strip_tag "$t"; done \
        | grep -viE 'alpha|beta|rc' \
        | grep -E '^[0-9]+\.' \
        | sort -V | tail -1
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

compare() {
    local name="$1" current="$2" latest="$3"
    checked=$((checked + 1))
    if [ -z "$latest" ]; then
        printf "  ${YELLOW}%-30s %s -> ???${NC}\n" "$name" "$current"
        errors=$((errors + 1))
    elif [ "${current#v}" = "${latest#v}" ]; then
        printf "  ${GREEN}%-30s %s${NC}\n" "$name" "$current"
    else
        printf "  ${RED}%-30s %s -> %s${NC}\n" "$name" "$current" "$latest"
        outdated=$((outdated + 1))
        if [ "$TSV" = 1 ]; then
            printf '%s\t%s\t%s\toutdated\t\n' "$name" "$current" "$latest" >&3
        fi
    fi
}

gh_release() {
    local repo="$1" pkg="$2"
    local current latest
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    latest=$(gh_latest "$repo" 2>/dev/null || echo "")
    compare "$pkg" "$current" "$latest"
}

gh_release_tag() {
    local repo="$1" pkg="$2"
    local current tag
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    tag=$(gh_api "https://api.github.com/repos/$repo/releases/latest" \
        | jq -r '.tag_name // empty' 2>/dev/null) || tag=""
    compare "$pkg" "$current" "$tag"
}

crate_release() {
    local crate="$1" pkg="${2:-$1}"
    local current latest
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    latest=$(crate_latest "$crate" 2>/dev/null || echo "")
    compare "$pkg" "$current" "$latest"
}

npm_release() {
    local npm_pkg="$1" pkg="${2:-$1}"
    local current latest
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    latest=$(npm_latest "$npm_pkg" 2>/dev/null || echo "")
    compare "$pkg" "$current" "$latest"
}

gh_release_semver() {
    local repo="$1" pkg="$2"
    local current latest
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    latest=$(gh_latest_semver "$repo" 2>/dev/null || echo "")
    compare "$pkg" "$current" "$latest"
}

gh_release_semver_prefix() {
    local repo="$1" pkg="$2" major="$3"
    local current latest
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    latest=$(gh_latest_semver_prefix "$repo" "$major" 2>/dev/null || echo "")
    compare "$pkg" "$current" "$latest"
}

apt_release() {
    local packages_url="$1" apt_pkg="$2" pkg="${3:-$2}"
    local current latest
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    latest=$(apt_latest "$packages_url" "$apt_pkg" 2>/dev/null || echo "")
    compare "$pkg" "$current" "$latest"
}

gcloud_release() {
    local pkg="$1"
    local current latest
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    latest=$(gcloud_latest 2>/dev/null || echo "")
    compare "$pkg" "$current" "$latest"
}

gitlab_release() {
    local project_id="$1" pkg="$2" host="${3:-gitlab.com}"
    local current latest
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    latest=$(gitlab_latest "$project_id" "$host" 2>/dev/null || echo "")
    compare "$pkg" "$current" "$latest"
}

gitlab_release_stable() {
    local project_id="$1" pkg="$2" host="${3:-gitlab.com}"
    local current latest
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    latest=$(gitlab_latest_stable "$project_id" "$host" 2>/dev/null || echo "")
    compare "$pkg" "$current" "$latest"
}

mozilla_release() {
    local key="$1" product="$2" pkg="${3:-$2}"
    local current latest
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    latest=$(mozilla_latest "$key" "$product" 2>/dev/null || echo "")
    compare "$pkg" "$current" "$latest"
}

ngrok_release() {
    local pkg="${1:-ngrok}"
    local current latest
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    latest=$(ngrok_latest 2>/dev/null || echo "")
    compare "$pkg" "$current" "$latest"
}

# The download links are prerendered on either page, varying between requests.
antigravity_latest() {
    curl -sfL "https://antigravity.google/download" "https://antigravity.google/download/linux" \
        | grep -oE 'antigravity-hub/[0-9][^/"]+/linux-x64' \
        | sed 's|antigravity-hub/||; s|/linux-x64||' | sort -uV | tail -1
}

antigravity_release() {
    local pkg="${1:-antigravity}"
    local current latest
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    latest=$(antigravity_latest 2>/dev/null || echo "")
    compare "$pkg" "$current" "$latest"
}

dnclient_release() {
    local pkg="${1:-dnclient}"
    local current latest
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    latest=$(dnclient_latest "$current" 2>/dev/null || echo "")
    compare "$pkg" "$current" "$latest"
}

autofirma_release() {
    local pkg="${1:-autofirma}"
    local current latest
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    latest=$(autofirma_latest 2>/dev/null || echo "")
    compare "$pkg" "$current" "$latest"
}

forgejo_release() {
    local repo="$1" pkg="$2" host="${3:-codeberg.org}"
    local current latest
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    latest=$(forgejo_latest "$repo" "$host" 2>/dev/null || echo "")
    compare "$pkg" "$current" "$latest"
}

echo "Checking package versions..."
echo ""

# --- Binary Downloads (GitHub) ---
echo "Binary Downloads (GitHub):"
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
gh_release "mullvad/mullvadvpn-app" "mullvad-vpn-desktop"
gh_release "shiftkey/desktop" "github-desktop"
gh_release "reviu-dev/reviu" "reviu"
gh_release "MaplePrivacyLabs/Maple" "maple"
gh_release "anomalyco/opencode" "opencode"
gh_release "stablyai/orca" "orca-ide"
echo ""

# --- Source Builds (GitHub) ---
echo "Source Builds (GitHub):"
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
gh_release "Martchus/syncthingtray" "syncthingtray"
gh_release "pvanek/qlipper" "qlipper"
gh_release "Martchus/cpp-utilities" "cpputilities"
gh_release "Martchus/qtforkawesome" "qtforkawesome"
gh_release "Martchus/qtutilities" "qtutilities"
gh_release "nayuki/QR-Code-generator" "qr-code-generator"
gh_release "SRombauts/SQLiteCpp" "sqlitecpp"
gh_release "libcpr/cpr" "cpr"
gh_release_semver "mrtazz/restclient-cpp" "restclient-cpp"
gh_release "capnproto/pycapnp" "python-pycapnp"
gh_release "TamtamHero/fw-fanctrl" "fw-fanctrl"
gh_release "tpm2-software/tpm2-tss" "tpm2-tss"
gh_release "tpm2-software/tpm2-tss-engine" "tpm2-tss-engine"
gh_release "tpm2-software/tpm2-abrmd" "tpm2-abrmd"
gh_release "tpm2-software/tpm2-pkcs11" "tpm2-pkcs11"
gh_release "acshk/acsccid" "acsccid"
gh_release "kaii-lb/overskride" "overskride"
gh_release "strawberrymusicplayer/strawberry" "strawberry"
gh_release "flxzt/rnote" "rnote"
gh_release "SeaDve/Kooha" "kooha"
gh_release "thesofproject/sof-bin" "sof-bin"
gh_release "Tarsnap/tarsnap" "tarsnap"
gh_release "franzos/podman-healthcheckd" "podman-healthcheckd"
gh_release "litehtml/litehtml" "litehtml"
gh_release "socketio/socket.io-client-cpp" "cpp-socketio-client"
gh_release "snwh/paper-icon-theme" "paper-icon-theme"
gh_release "thegala/qxkb" "qxkb"
gh_release "ForkAwesome/Fork-Awesome" "fork-awesome"
gh_release "getsentry/sentry-native" "sentry-native"
gh_release "Rikorose/DeepFilterNet" "deepfilternet-ladspa"
gh_release "franzos/jota" "jota"
gh_release "franzos/arbtt-capture-wl" "arbtt-capture-wl"
gh_release "franzos/vatic" "vatic"
gh_release "franzos/vpnmux" "vpnmux"
gh_release "FastFlowLM/FastFlowLM" "fastflowlm"
gh_release "importantimport/hatsu" "hatsu"
gh_release "amd/xdna-driver" "xrt-plugin-amdxdna"
gh_release "Jmgr/actiona" "actiona"
gh_release "Huluti/Curtail" "curtail"
gh_release "jesseduffield/lazydocker" "lazydocker"
gh_release "containers/podman-tui" "podman-tui"
gh_release "marhkb/pods" "pods"
gh_release "ankitpokhrel/jira-cli" "jira-cli"
gh_release "Qalculate/libqalculate" "libqalculate"
gh_release "Qalculate/qalculate-gtk" "qalculate-gtk"
# noctalia-4 (Quickshell-based) and noctalia-5 (from-scratch rewrite) are
# both tagged in the same upstream repo (renamed from noctalia-shell to
# noctalia), so /releases/latest always resolves to the newest v5 tag.
# Filter by major-version line instead of trusting "latest".
gh_release_semver_prefix "noctalia-dev/noctalia" "noctalia-4" "4"
gh_release_semver_prefix "noctalia-dev/noctalia" "noctalia-5" "5"
gh_release "franzos/mouse-debounce" "mouse-debounce"
gh_release "vladest/googlemaps" "qt-location-plugin-googlemap"
gh_release_semver "tastytea/mastodonpp" "mastodonpp"
gh_release "franzos/shelf" "shelf"
gh_release "franzos/guix-install" "guix-install"
gh_release "rustmailer/bichon" "bichon"
# Upstream is on a 1.0.0 release-candidate line, so /releases/latest still
# points at the older 0.7.x stable.
gh_release_semver "peteonrails/voxtype" "voxtype"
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
gh_release "LizardByte/Sunshine" "sunshine"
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
compare "hunspell-dict-en" \
    "$(grep -A4 '^(define (scowl-hunspell-dictionary' "$PKG_DIR/document.scm" | grep -oP '\(version "\K[^"]+')" \
    "$(gh_latest "en-wl/wordlist" 2>/dev/null || echo "")"
echo ""

# --- Crates.io ---
echo "Crates.io:"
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
echo ""

# --- Other APIs (npm, GitLab, Forgejo) ---
echo "Other APIs:"
gh_release_semver "microsoft/vscode" "vscode"
npm_release "@anthropic-ai/claude-code" "claude-code"
gitlab_release "250833" "gitlab-runner"
gitlab_release_stable "20101" "papers" "gitlab.gnome.org"
gitlab_release "25974" "libmks" "gitlab.gnome.org"
gitlab_release "23104371" "darkman"
gitlab_release_stable "4484878" "apparmor"
gcloud_release "google-cloud-cli"
mozilla_release "LATEST_THUNDERBIRD_VERSION" "thunderbird"
ngrok_release "ngrok"
dnclient_release "dnclient"
antigravity_release "antigravity"
autofirma_release "autofirma"
echo ""

# --- Manual Check Required ---
# These packages don't have a clean API for version lookup
echo "Manual Check Required:"
manual() {
    local pkg="$1" url="$2"
    local current
    current=$(pkg_version "$pkg")
    [ -z "$current" ] && return
    checked=$((checked + 1))
    printf "  ${YELLOW}%-30s %-14s %s${NC}\n" "$pkg" "$current" "$url"
    if [ "$TSV" = 1 ]; then
        printf '%s\t%s\t\tmanual\t%s\n' "$pkg" "$current" "$url" >&3
    fi
}

manual "claude-desktop"  "https://claude.ai/download (apt index returns 403; only the pool debs are public)"
manual "cursor"          "https://www.cursor.com/changelog"
manual "monit"           "https://mmonit.com/monit/changes/"
manual "gradle-8"        "https://gradle.org/releases/ (pinned to 8.x line)"
manual "gradle-7"        "https://gradle.org/releases/ (pinned to 7.x line)"
manual "xrt"             "https://github.com/Xilinx/XRT/releases"
manual "ghostty"         "https://github.com/dariogriffo/ghostty-debian/releases"
manual "ectool"          "https://gitlab.howett.net/DHowett/ectool/-/commits/master (git-pinned)"
manual "noctalia-qs"     "https://github.com/noctalia-dev/noctalia-qs/commits/main (git-pinned)"
manual "bitwig-studio"   "https://www.bitwig.com/download/"
manual "arbtt"           "https://hackage.haskell.org/package/arbtt"
manual "rtkit"           "https://gitlab.freedesktop.org/pipewire/rtkit/-/tags"
manual "chkrootkit"      "http://www.chkrootkit.org/"
manual "easyeffects-presets-framework" "https://github.com/FrameworkComputer/linux-docs (git-pinned)"
manual "litebrowser"     "https://github.com/litehtml/litebrowser-linux (git-pinned)"
manual "radicle-desktop" "https://radicle.dev/desktop"
manual "gitkraken"       "https://help.gitkraken.com/gitkraken-desktop/current/"
manual "metasploit-framework" "https://github.com/rapid7/metasploit-framework/tags (commit-pinned, ahead of latest tag)"
manual "oculante-next"   "https://github.com/woelper/oculante/commits/master (git-pinned)"
manual "libmks-next"     "https://gitlab.gnome.org/GNOME/libmks/-/commits/main (git-pinned)"
manual "unicode-emoji"   "https://www.unicode.org/Public/emoji/"
manual "usbutils"        "https://mirrors.edge.kernel.org/pub/linux/utils/usb/usbutils/"
manual "iw"              "https://mirrors.edge.kernel.org/pub/software/network/iw/"
manual "net-tools"       "https://sourceforge.net/projects/net-tools/files/"
manual "opensnitch-daemon" "https://github.com/franzos/opensnitch/commits/master (git-pinned)"
echo ""

# --- Summary ---
echo "---"
echo "Checked: $checked | Outdated: $outdated | Errors: $errors"
