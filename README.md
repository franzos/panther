# My guix channel "panther"

This repository contains GUIX package defintions maintained primarily by [Franz Geffke](https://gofranz.com).

## Channel Definition

```scheme
(cons* (channel
        (name 'pantherx)
        (url "https://codeberg.org/gofranz/panther.git")
        ;; Enable signature verification
        (introduction
         (make-channel-introduction
          "54b4056ac571611892c743b65f4c47dc298c49da"
          (openpgp-fingerprint
           "A36A D41E ECC7 A871 1003  5D24 524F EB1A 9D33 C9CB"))))
       %default-channels)
```

## Substitute Server

**URL:** `https://substitutes.guix.gofranz.com`

```scheme
;; Public key
(public-key
 (ecc
  (curve Ed25519)
  (q #0096373009D945F86C75DFE96FC2D21E2F82BA8264CB69180AA4F9D3C45BAA47#)))
```

```bash
# Authorize
sudo guix archive --authorize < /path/to/key.pub
```

Already configured if using `%os-base-services` or `%os-desktop-services`.

## Home Services

### Bichon

[Bichon](https://github.com/rustmailer/bichon) is a self-hosted email archiver: it syncs IMAP accounts, indexes messages for full-text search, and serves a REST API and web interface. It is not an email client — it can't send, compose, or reply. This runs it as a user daemon, with data under `$XDG_DATA_HOME/bichon` and the log under `$XDG_LOG_HOME`.

It reuses the shared `bichon-configuration` record from `(px services mail)` — see the [system service](#bichon-1) for the full field list. The encryption password is read from a file you manage. Differences from the system service:

- **No system user/group** — runs as your user; `user`/`group` are ignored.
- **Data under XDG** — `root-dir` defaults to `$XDG_DATA_HOME/bichon` (`~/.local/share/bichon`) instead of `/var/lib/bichon`, unless you set it explicitly. The full-text index and blob store nest under it (`bichon-indices/`, `bichon-storage/`), and the daemon log goes to `$XDG_LOG_HOME/bichon.log` (`~/.local/var/log/bichon.log`). The service creates the data and log directories on activation.
- **Binds localhost** — `bind-ip` defaults to `127.0.0.1`, not all interfaces. Set it explicitly to expose the daemon on your network.

**Encryption password:** create the password file before first start (the daemon won't start without it):

```bash
install -d -m 700 ~/.config/bichon
printf '%s' "$(openssl rand -base64 48)" > ~/.config/bichon/encrypt-password
chmod 600 ~/.config/bichon/encrypt-password
```

`printf '%s'` keeps the trailing newline out so the file is exactly the secret. Back it up — this key encrypts your stored IMAP credentials, and it's write-once.

**Usage:**

```scheme
(use-modules (px home services mail)
             (px services mail))

(service home-bichon-service-type
         (bichon-configuration
          (encrypt-password-file "/home/user/.config/bichon/encrypt-password")))
```

**Default credentials:** first start creates `admin` / `admin@bichon` — change it immediately via the web interface (Settings → Profile).

**Service management:**

```bash
herd start bichon    # Start daemon
herd stop bichon     # Stop daemon
herd status bichon   # Check status
```

### Darkman

The darkman home service lives upstream now: `home-darkman-service-type` in `(gnu home services desktop)`. This channel's copy was removed in 4f51b01; see `etc/news.txt` for the migration notes.

### Foot Server

Foot server mode runs the foot terminal emulator as a background daemon, allowing fast terminal startup with `footclient`.

The server needs a running compositor, so it starts after Guix's `wayland-display` service, which waits up to 10 seconds for one. If your compositor comes up later, run `herd start foot-server` from it, or raise the limit with `(service home-wayland-service-type 60)` from `(gnu home services desktop)`.

**Usage:**

```scheme
(use-modules (px home services foot))

;; Default configuration
(service home-foot-server-service-type)

;; With custom config file
(service home-foot-server-service-type
         (home-foot-server-configuration
          (config-file "/path/to/foot.ini")))

;; With hold option (remain open after child exits)
(service home-foot-server-service-type
         (home-foot-server-configuration
          (hold? #t)))
```

**Connecting to server:**

```bash
footclient           # Open new terminal window
footclient -- htop   # Open terminal running specific command
```

**Service management:**

```bash
herd start foot-server    # Start server
herd stop foot-server     # Stop server
herd status foot-server   # Check status
```

### Unattended Upgrade

Periodically runs `guix pull` followed by `guix home reconfigure`. Drop-in home equivalent of the system `unattended-upgrade-service-type` with battery awareness — upgrades are skipped when the laptop is on battery power.

**Usage:**

```scheme
(use-modules (px home services unattended-upgrade))

;; Minimal configuration (config-file is required)
(service home-unattended-upgrade-service-type
         (home-unattended-upgrade-configuration
          (config-file "/home/user/dotfiles/home/home.scm")
          (channels #~
                    (cons* (channel
                            (name 'my-channel)
                            (url "https://example.com/channel.git"))
                           %default-channels))))

;; Full configuration
(service home-unattended-upgrade-service-type
         (home-unattended-upgrade-configuration
          (config-file "/home/user/dotfiles/home/home.scm")
          (skip-on-battery? #t)
          (schedule "0 19 * * *")
          (channels #~ %default-channels)))
```

**Configuration options:**

| Field | Default | Description |
|-------|---------|-------------|
| `config-file` | (required) | Path to `home.scm` configuration file |
| `channels` | `%default-channels` | Gexp producing a list of channels for `guix pull -C` |
| `schedule` | `"0 19 * * *"` | Cron schedule string |
| `system-expiration` | 90 days | Max age of home generations before deletion |
| `maximum-duration` | 3600 | Max seconds the upgrade may run |
| `skip-on-battery?` | `#f` | Skip upgrade when on battery power |
| `log-file` | `~/.local/state/unattended-home-upgrade.log` | Log file path |
| `warm-packages` | `'()` | List of package names to `guix build` after reconfigure |

**Service management:**

```bash
herd status unattended-home-upgrade   # Check status
herd trigger unattended-home-upgrade  # Trigger upgrade now
```

### Podman Healthcheckd

Runs podman container healthchecks on systems without systemd.

**Usage:**

```scheme
(use-modules (px services containers))

;; Default configuration
(service home-podman-healthcheckd-service-type)

;; With custom log level
(service home-podman-healthcheckd-service-type
         (home-podman-healthcheckd-configuration
          (log-level "debug")))
```

**Service management:**

```bash
herd start podman-healthcheckd    # Start daemon
herd stop podman-healthcheckd     # Stop daemon
herd status podman-healthcheckd   # Check status
```

### wayvnc

[wayvnc](https://github.com/any1/wayvnc) shares a running wlroots-based Wayland session over VNC. It attaches to the compositor you're already using, creates virtual input devices, and serves an output over RFB.

Credentials stay out of the world-readable store. Activation creates `~/.local/state/wayvnc` at 0700 and, if they aren't there yet, generates a self-signed secp384r1 certificate and a PKCS#1 RSA key; the config file is written next to them at 0600. The RSA key isn't really optional - neatvnc offers RSA-AES either way, and with no key on disk it makes a fresh one per start, so clients warn about a changed host key on every restart.

Authentication defaults to PAM, which needs [the PAM system service](#wayvnc-pam). For a fixed password instead, set `enable-pam?` to `#f` and point `password-file` at a file you manage.

**Usage:**

```scheme
(use-modules (px home services wayvnc))

;; PAM auth, generated TLS + RSA credentials, listening on localhost
(service home-wayvnc-service-type)

;; Reachable over a Tailscale address, with that address in the certificate
(service home-wayvnc-service-type
         (home-wayvnc-configuration
          (address "100.64.0.5")
          (tls-common-name "desk.tail1234.ts.net")
          (tls-subject-alt-names
           '("DNS:desk.tail1234.ts.net" "IP:100.64.0.5"))))

;; Fixed password instead of PAM
(service home-wayvnc-service-type
         (home-wayvnc-configuration
          (enable-pam? #f)
          (username "franz")
          (password-file "/home/franz/.config/wayvnc/password")))
```

Whatever address you connect to has to appear in `tls-subject-alt-names`, or clients that check the certificate refuse it. The default binds localhost; prefer an overlay network address over `0.0.0.0`.

**Configuration options:**

| Field | Default | Description |
|-------|---------|-------------|
| `wayvnc` | `wayvnc-0.10` | The wayvnc package to run |
| `openssl` | `openssl` | Package used to generate credentials |
| `address` | `"localhost"` | Listen address |
| `port` | `5900` | Listen port |
| `enable-auth?` | `#t` | Require clients to authenticate |
| `enable-pam?` | `#t` | Authenticate against PAM instead of a fixed password |
| `username` | unset | User name clients must supply; ignored under PAM |
| `password-file` | unset | File whose first line is the password; ignored under PAM |
| `tls` | `'generate` | `'generate`, a `(key-file . cert-file)` pair, or `#f` for no TLS |
| `tls-common-name` | `"localhost"` | CN of the generated certificate |
| `tls-subject-alt-names` | `'("DNS:localhost" "IP:127.0.0.1")` | SANs of the generated certificate |
| `rsa-key` | `'generate` | `'generate`, a path to your own key, or `#f` |
| `credentials-directory` | `".local/state/wayvnc"` | Credentials and config, relative to `$HOME` |
| `desktop?` | `#f` | Capture every output instead of one |
| `output` | unset | Name of the output to capture |
| `seat` | unset | Seat to use for input |
| `desktop-name` | unset | Desktop name reported to clients |
| `max-fps` | `30` | Frame rate limit |
| `gpu?` | `#f` | Enable the features that need a GPU |
| `render-cursor?` | `#f` | Draw the cursor into the frame |
| `disable-input?` | `#f` | Refuse remote input, making the session view-only |
| `detached?` | `#f` | Start without a compositor and wait to be attached |
| `log-level` | `"warning"` | `error` / `warning` / `info` / `debug` / `trace` / `quiet` |
| `extra-config` | `'()` | Extra lines appended to the wayvnc config file |
| `extra-options` | `'()` | Extra command line options |
| `environment-variables` | `'()` | `NAME=value` strings added to wayvnc's environment |
| `auto-start?` | `#f` | Start with the home Shepherd |

**Starting it:**

`auto-start?` is `#f` on purpose: wayvnc needs `WAYLAND_DISPLAY` pointing at a compositor that's already up, which isn't true at login, and the home Shepherd passes on the environment it inherited back then. Either `herd start wayvnc` from inside the session, or set `detached? #t` and attach once it exists:

```bash
wayvncctl attach wayland-1   # attach to that compositor's socket
wayvncctl output-list        # show what can be captured
wayvncctl detach
```

If the socket isn't `wayland-0`, pin it with `(environment-variables '("WAYLAND_DISPLAY=wayland-1"))`.

Reconfiguring rewrites the config file, but wayvnc can't reload it - a running server keeps the old settings until you restart it.

## System Services

### Bichon

[Bichon](https://github.com/rustmailer/bichon) is a self-hosted email archiver written in Rust: it syncs IMAP accounts, indexes messages for full-text search (embedded storage — no external database), and serves a REST API and web interface on port `15630`. It is not an email client — it cannot send, compose, or reply. The service creates a dedicated `bichon:bichon` system user, the data directory at `/var/lib/bichon`, and rotates `/var/log/bichon.log` — no manual setup beyond the encryption password.

**Encryption password:** Bichon encrypts stored credentials with a password you provide. The service takes a *path* to a file holding that password (`encrypt-password-file`), so the secret never lands in the world-readable store. Create it before first start:

```bash
sudo install -d -m 700 /etc/bichon
openssl rand -base64 48 | tr -d '\n' | sudo tee /etc/bichon/encrypt-password >/dev/null
sudo chmod 600 /etc/bichon/encrypt-password
```

`tr -d '\n'` strips the trailing newline so the file is exactly the secret. Back it up — this key encrypts your stored IMAP credentials, and it's write-once: regenerating it against an existing data directory makes the stored data undecryptable. The service hands Bichon a copy at each start, so the file can stay root-only. Without the file, the service doesn't start.

**Usage:**

```scheme
(use-modules (px services mail))

;; Minimal — encrypt-password-file is required
(service bichon-service-type
         (bichon-configuration
          (encrypt-password-file "/etc/bichon/encrypt-password")))

;; Behind a reverse proxy, with the SMTP receiver enabled
(service bichon-service-type
         (bichon-configuration
          (encrypt-password-file "/etc/bichon/encrypt-password")
          (bind-ip "127.0.0.1")
          (public-url "https://archive.example.org")
          (enable-smtp? #t)))
```

**Default credentials:** first start creates `admin` / `admin@bichon` — change it immediately via the web interface (Settings → Profile).

**Configuration options:**

| Field | Default | Description |
|-------|---------|-------------|
| `package` | `bichon` | The bichon package to use |
| `root-dir` | `"/var/lib/bichon"` | Data directory (`BICHON_ROOT_DIR`) |
| `encrypt-password-file` | (required) | Path to a file holding the credential-encryption password (`BICHON_ENCRYPT_PASSWORD_FILE`) |
| `http-port` | `15630` | HTTP / web interface port (`BICHON_HTTP_PORT`) |
| `bind-ip` | `"127.0.0.1"` | Listen address (`BICHON_BIND_IP`); `"0.0.0.0"` exposes it on your network, so change the default login first |
| `public-url` | unset | Public URL used in generated links (`BICHON_PUBLIC_URL`) |
| `base-url` | unset | Base path when behind a reverse proxy (`BICHON_BASE_URL`) |
| `log-level` | `"info"` | `trace` / `debug` / `info` / `warn` / `error` (`BICHON_LOG_LEVEL`) |
| `enable-smtp?` | `#f` | Enable the SMTP receiver (`BICHON_ENABLE_SMTP`) |
| `smtp-port` | `2525` | SMTP receiver port (`BICHON_SMTP_PORT`) |
| `index-dir` | `{root}/bichon-indices` | Full-text index directory (`BICHON_INDEX_DIR`) |
| `data-dir` | `{root}/bichon-storage` | Blob storage directory (`BICHON_DATA_DIR`) |
| `extra-env` | `'()` | Extra `BICHON_*` settings as an alist of `(string . string)` |
| `user` | `"bichon"` | System user to run as |
| `group` | `"bichon"` | System group |

Any setting not exposed above can be passed through `extra-env`, e.g. `(extra-env '(("BICHON_SYNC_CONCURRENCY" . "8")))`.

**Required ports:**

- TCP/15630 — HTTP REST API and web interface
- TCP/2525 — SMTP receiver (only when `enable-smtp?` is `#t`)

**Storage caveat:** Bichon does not support writing data to network filesystems (NFS, CIFS/SMB) — `root-dir` must be on local storage.

**Service management:**

```bash
herd status bichon   # Check status
herd start bichon    # Start daemon
herd stop bichon     # Stop daemon
```

### Unattended Upgrade

Drop-in replacement for `(gnu services admin)` `unattended-upgrade-service-type` with battery awareness. All upstream fields are preserved; additions are `skip-on-battery?` and `system-load-paths`.

**Usage:**

```scheme
(use-modules (px services unattended-upgrade))

(service unattended-upgrade-service-type
         (unattended-upgrade-configuration
          (schedule "0 17 * * *")
          (skip-on-battery? #t)
          (system-load-paths '("/home/user/dotfiles/system"))
          (channels #~
                    (cons* (channel
                            (name 'my-channel)
                            (url "https://example.com/channel.git"))
                           %default-channels))))
```

**Additional configuration options:**

| Field | Default | Description |
|-------|---------|-------------|
| `skip-on-battery?` | `#f` | Skip upgrade when on battery power |
| `system-load-paths` | `'()` | Extra `-L` load paths for `guix system reconfigure` |
| `pause-file` | `"/var/lib/unattended-upgrade/paused"` | Upgrades are skipped while this file exists |
| `status-file` | `"/var/lib/unattended-upgrade/status"` | Time, result and duration of the last run |

All other fields (`operating-system-file`, `schedule`, `channels`, `reboot?`, `services-to-restart`, `system-expiration`, `maximum-duration`, `log-file`) match the upstream `(gnu services admin)` defaults.

**Caveat on `system-load-paths`:** Guix only stores the top-level configuration file in the store (`/run/current-system/configuration.scm`), not its imported modules. If your config imports local modules (e.g. `(common)`) that live outside a channel, you need `system-load-paths` so the unattended upgrade can find them. These modules are resolved from disk at upgrade time — not from a stored snapshot — so they should be kept in sync with your configuration.

**Battery detection:** Reads `/sys/class/power_supply/*/type` to locate AC adapters and checks their `online` status via sysfs. Desktops without battery info proceed normally.

### Chrony

Runs `chronyd`, the NTP daemon from the [Chrony project](https://chrony-project.org). Keeps the system clock in sync with the configured time servers. The service creates a dedicated `chrony:chrony` system user and the drift directory at `/var/lib/chrony` — no manual setup required.

chrony replaces ntpd, which `%desktop-services` and `%os-desktop-services` include. Running both is a build error (`service 'ntpd' provided more than once`), so remove it:

```scheme
(modify-services %os-desktop-services
  (delete ntp-service-type))
```

**Default configuration uses NTS** ([RFC 8915](https://www.rfc-editor.org/rfc/rfc8915)) to authenticate time packets via TLS, preventing on-path attackers from forging NTP responses. The default sources are a geographically diverse mix of Stratum 1 servers:

```
server time.cloudflare.com iburst nts
server nts.netnod.se iburst nts
server ptbtime1.ptb.de iburst nts
server ptbtime2.ptb.de iburst nts
server ntppool1.time.nl iburst nts
driftfile /var/lib/chrony/drift
ntsdumpdir /var/lib/chrony
makestep 1.0 3
rtcsync
```

`ntsdumpdir` caches NTS cookies across restarts so the TLS handshake isn't repeated on every boot. There is currently no NTS pool — TLS certificates break the traditional `pool.ntp.org` pooling model, so sources are listed individually.

**Firewall requirement:** NTS needs outbound **TCP/4460** (NTS-KE handshake) in addition to the usual **UDP/123** (NTP). If TCP/4460 is blocked, `chronyc -N authdata` will show zeros in the KeyID/Type/KLen columns and the sources will never come up.

**First-boot caveat:** NTS certificate validation requires a roughly-correct clock. If the RTC is badly wrong, the TLS handshake will fail and chronyd won't be able to bootstrap. On fresh systems with unreliable RTCs, temporarily add an unauthenticated `pool 2.pool.ntp.org iburst` line until the clock is close enough for TLS to work.

**Usage:**

```scheme
(use-modules (px services ntp))

;; Default — five NTS-enabled sources (see above)
(service chrony-service-type)

;; With a custom chrony.conf
(service chrony-service-type
         (chrony-service-configuration
          (config "server time.cloudflare.com iburst nts
server ptbtime1.ptb.de iburst nts
driftfile /var/lib/chrony/drift
ntsdumpdir /var/lib/chrony
makestep 1.0 3
rtcsync
")))
```

**Configuration options:**

| Field | Default | Description |
|-------|---------|-------------|
| `package` | `chrony` | The chrony package to use |
| `config` | Five NTS sources + `driftfile` / `ntsdumpdir` / `makestep` / `rtcsync` | Raw `chrony.conf` contents |

**Service management:**

```bash
sudo herd status chrony          # Check status
sudo herd configuration chrony   # Print path to generated chrony.conf
sudo chronyc sources             # Show NTP sources and reachability
sudo chronyc tracking            # Show clock sync status
sudo chronyc -N authdata         # Verify NTS: KeyID/Type/KLen should be non-zero
```

### Forseti Stack

[Forseti](https://github.com/franzos/forseti) is a login, consent, and account portal for an [Ory Kratos](https://www.ory.sh/kratos/) (identity) and [Ory Hydra](https://www.ory.sh/hydra/) (OAuth2/OIDC) deployment. This channel packages all three (`forseti`, `ory-kratos`, `ory-hydra`) and provides a service-type for each, plus a `forseti-stack-services` helper that wires them together from a single public URL.

The three daemons serve plaintext HTTP on loopback. A TLS-terminating reverse proxy fronts the public origin (`base-url`) and routes browser traffic to Forseti's public port (3000). Hydra (4444) and Kratos (4433) public ports are reached server-to-server; the admin ports (4445 / 4434) and Forseti's internal listener (8081) must not be exposed.

Postgres uses unix-socket peer authentication: each daemon runs as a system user whose name equals its database role (`kratos`, `hydra`, `forseti`), so no database passwords exist anywhere. The stack creates the roles and databases when `manage-postgres?` is `#t`.

**Usage (the whole stack):**

`forseti-stack-services` returns a *list* of services, so splice it into your `services` field rather than wrapping it in `service`:

```scheme
(use-modules (px services forseti))

(operating-system
  ;; ...
  (services
   (append
    (forseti-stack-services
     (forseti-stack-configuration
      (base-url "https://id.example.com")))
    %base-services)))
```

**Secrets:** real secrets stay in operator-supplied env-files under `secrets-directory` (default `/etc/forseti`, root-owned 0600). Shepherd reads them as root before it starts each daemon as its own user, and a daemon whose file is missing doesn't start. The database DSN is *not* a secret (peer auth) and is set for you. Create the env-files before first start:

```bash
sudo install -d -m 700 /etc/forseti

# Hydra: system secret (>= 16 bytes)
printf 'SECRETS_SYSTEM=%s\n' "$(openssl rand -hex 16)" \
  | sudo tee /etc/forseti/hydra.env >/dev/null

# Kratos: cookie (>= 16 bytes) + cipher (EXACTLY 32 bytes)
sudo tee /etc/forseti/kratos.env >/dev/null <<EOF
SECRETS_COOKIE=$(openssl rand -hex 16)
SECRETS_CIPHER=$(openssl rand -hex 16)
EOF

# Forseti: audit token + cookie secret (>= 32 bytes each)
sudo tee /etc/forseti/forseti.env >/dev/null <<EOF
FORSETI_AUDIT__WEBHOOK_TOKEN=$(openssl rand -hex 32)
FORSETI_SECURITY__COOKIE_SECRET=$(openssl rand -hex 32)
EOF

sudo chmod 600 /etc/forseti/*.env
```

`openssl rand -hex 16` produces 32 hex characters (32 bytes), which satisfies the Kratos cipher length.

The files hold one `KEY=value` per line, plus blank lines and `#` comments. Values are taken literally: no quotes, no `export`, no `$` expansion. They have to be ASCII. Restart the daemon after a change.

**Audit log:** with `audit-webhook?` on, Kratos reports registrations, sign-ins and account changes to Forseti's audit log. Both use the token in `forseti.env`. `kratos.yml` in the store only has a placeholder; each start of Kratos writes a copy with the token to `/var/run/kratos.yml`, readable only by the `kratos` user. Without a token of at least 32 characters (letters, digits and `._~+/=-`), Kratos doesn't start. After changing it, restart both `kratos` and `forseti`.

If Forseti accepts several tokens (`FORSETI_AUDIT__WEBHOOK_TOKEN=["new","old"]`), set `FORSETI_AUDIT_TOKEN` in `kratos.env` to the one Kratos sends. It wins over `forseti.env`, so it has to be one of Forseti's.

**Verified addresses:** signing in with a password or passkey needs a verified email address. Existing users without one get a verification mail at their next login and have to confirm it first, so set up mail before you upgrade.

**Mail:** Kratos sends verification and recovery mail through the relay in `kratos.env`. Without it, the mails stay in the queue:

```bash
sudo tee -a /etc/forseti/kratos.env >/dev/null <<'EOF'
COURIER_SMTP_CONNECTION_URI=smtps://user:password@smtp.example.com:465/
COURIER_SMTP_FROM_ADDRESS=accounts@example.com
EOF
```

Percent-encode special characters in the user name and password, since it's a URI.

**Reverse proxy (HAProxy, single host):** the three daemons share one public origin (`base-url`), split by path. Forseti is at the root; Hydra mounts under `/hydra` and Kratos under `/kratos`, and the proxy strips those prefixes before the upstream (Hydra and Kratos do not honour subpath mounting). The generated configs follow this layout: Hydra's `issuer`/`public` is `base-url/hydra`, Kratos's `base_url` is `base-url/kratos`, and Forseti's login/consent pages plus the DCR endpoint stay at the root. This matches the "Shape 1" topology in Forseti's own [`docs/operator-guide-proxy.md`](https://github.com/franzos/forseti/blob/master/docs/operator-guide-proxy.md), which is the authoritative reference (it also covers subdomain and CORS/cookie details).

HAProxy is the recommended proxy. The config below targets the stack's loopback ports:

```haproxy
frontend fe_accounts
    bind *:443 ssl crt /etc/haproxy/certs/accounts.example.com.pem alpn h2,http/1.1
    http-request redirect scheme https code 301 unless { ssl_fc }

    # Trust only our own forwarded headers (strip client-sent first).
    http-request del-header X-Forwarded-For
    http-request del-header X-Forwarded-Proto
    http-request del-header X-Forwarded-Host
    http-request set-header X-Forwarded-Proto https
    http-request set-header X-Forwarded-Host  %[req.hdr(host)]
    http-request set-header X-Real-IP         %[src]
    http-request set-header X-Forwarded-For   %[src]

    # Capture the routing target in a var BEFORE replace-path mutates the path:
    # use_backend ACLs are evaluated after the rewrite, so a path_beg test on
    # the use_backend line would miss once the prefix has been stripped.
    acl p_hydra  path_beg /hydra/
    acl p_kratos path_beg /kratos/
    http-request set-var(txn.be) str(hydra)  if p_hydra
    http-request set-var(txn.be) str(kratos) if p_kratos

    # Strip the prefix before the upstream sees it (they serve at root).
    http-request replace-path ^/hydra/?(.*)  /\1 if p_hydra
    http-request replace-path ^/kratos/?(.*) /\1 if p_kratos

    use_backend be_hydra  if { var(txn.be) -m str hydra }
    use_backend be_kratos if { var(txn.be) -m str kratos }
    default_backend be_forseti

backend be_forseti
    server forseti 127.0.0.1:3000 check
backend be_hydra      # Hydra public; admin :4445 stays on loopback, never proxied
    server hydra  127.0.0.1:4444 check
backend be_kratos     # Kratos public; admin :4434 stays on loopback, never proxied
    server kratos 127.0.0.1:4433 check
```

`X-Forwarded-Proto: https` is mandatory: without it Hydra and Kratos emit `http://` URLs and drop `Secure` from cookies. The generated Hydra config trusts that header from loopback (`serve.tls.allow_termination_from`), so no `--dev` is needed in production. Never proxy the admin ports (4445 / 4434) or Forseti's internal listener (8081). If you add a `Content-Security-Policy`, it must allow Forseti's inline pre-paint theme script (see the operator guide).

**Quick test without a proxy:** set `dev?` to `#t` so the Ory daemons accept the https issuer over plain HTTP. Never use `dev?` in production.

**forseti-stack-configuration options:**

| Field | Default | Description |
|-------|---------|-------------|
| `base-url` | (required) | Public https origin; the issuer and all UI/redirect URLs derive from it |
| `manage-postgres?` | `#t` | Provision Postgres plus the kratos/hydra/forseti roles and databases |
| `postgres-requirement` | `'(postgres)` | Shepherd services the daemons wait for when `manage-postgres?` is `#f`. Use `'()` for a database on another host, and set `DSN` in `kratos.env` and `hydra.env` |
| `secrets-directory` | `"/etc/forseti"` | Directory holding the per-service env-files |
| `enable-dynamic-client-registration?` | `#f` | Enable Hydra DCR (`/oauth2/register`) for MCP-style clients |
| `audit-webhook?` | `#t` | Report Kratos registrations, sign-ins and account changes to Forseti's audit log |
| `dev?` | `#f` | Run the Ory daemons with `--dev` (no proxy needed); never in production |
| `kratos` / `hydra` / `forseti` | unset | Override the generated config file for a service with your own file-like. It's used as is: a `kratos` of your own brings its own audit hooks and token |
| `postgres-host` | `"localhost"` | Reserved; peer auth uses the local socket |
| `kratos-log-file` / `hydra-log-file` / `forseti-log-file` | `/var/log/{kratos,hydra,forseti}.log` | Per-service log files |

**Standalone services:** Hydra and Kratos do not require Forseti. Use `ory-hydra-service-type` / `ory-kratos-service-type` directly with your own `config-file`; each runs a one-shot `migrate sql` (gated by `auto-migrate?`) before the serve daemon.

| Field (`ory-kratos` / `ory-hydra`) | Default | Description |
|-------|---------|-------------|
| `config-file` | (required) | The kratos.yml / hydra.yml |
| `environment-variables` | `'()` | Non-secret env (e.g. `DSN`) as a `(string . string)` alist |
| `environment-file` | `/etc/forseti/{kratos,hydra}.env` | Operator-supplied secrets file, read as root at start; `#f` for none |
| `forseti-environment-file` | `#f` | `ory-kratos` only, set by the stack: where the audit token comes from when `config-file` has the placeholder `@FORSETI_AUDIT_TOKEN@` |
| `auto-migrate?` | `#t` | Run `migrate sql` as a one-shot before serve |
| `dev?` | `#f` | Append `--dev` to the serve command |
| `user` / `group` | `"ory"` | System user/group (the stack overrides these to the per-role names) |
| `state-directory` | `/var/lib/ory-{kratos,hydra}` | Daemon working directory |
| `log-file` | `/var/log/{kratos,hydra}.log` | Shepherd log file |
| `requirement` | `'(postgres)` | Extra shepherd requirements |

`forseti-service-type` mirrors these (default user/group `forseti`, `requirement` `'(hydra kratos postgres)`, no `auto-migrate?` / `dev?`). It reads its config via `FORSETI_CONFIG_PATH` and uses sqlite under its state directory unless you set `FORSETI_DATABASE__URL` in `forseti.env`.

**Service management:**

```bash
herd status                  # list all services
herd status forseti          # one daemon
sudo herd start postgres-roles   # one-shot: create roles + databases

# Verify the stack is wired
curl -s http://localhost:4444/.well-known/openid-configuration   # issuer == base-url/hydra
curl -s http://localhost:3000/healthz                            # forseti -> ok
```

### IOTA Node

Run an IOTA full node or validator node.

**Prerequisites:**

1. Create configuration file (e.g., `/etc/iota/fullnode.yaml`)
2. Download genesis blob for your network (mainnet/testnet/devnet)
3. For validators: generate key pairs

**Usage:**

```scheme
(use-modules (px services iota))

;; Basic full node
(service iota-node-service-type
         (iota-node-configuration
          (config-file "/etc/iota/fullnode.yaml")))

;; With custom settings
(service iota-node-service-type
         (iota-node-configuration
          (config-file "/etc/iota/validator.yaml")
          (data-directory "/var/lib/iota")
          (log-file "/var/log/iota-node.log")
          (log-level "info,iota_core=debug,consensus=debug")))
```

**Service management:**

```bash
herd status iota-node   # Check status
herd start iota-node    # Start node
herd stop iota-node     # Stop node
```

**Configuration options:**

| Field | Default | Description |
|-------|---------|-------------|
| `config-file` | (required) | Path to fullnode.yaml or validator.yaml |
| `user` | `"iota"` | System user to run as |
| `group` | `"iota"` | System group |
| `data-directory` | `"/var/lib/iota"` | Database and state storage |
| `log-file` | `"/var/log/iota-node.log"` | Log output location |
| `log-level` | `"info,iota_core=debug,..."` | Rust log levels |

**Required ports:**

- TCP/9000 - JSON-RPC
- UDP/8084 - P2P sync

### RealtimeKit

RealtimeKit grants real-time scheduling to user processes on request. Required by PipeWire and PulseAudio for low-latency audio.

**Usage:**

```scheme
(use-modules (gnu services dbus))

(service rtkit-service-type)
```

`rtkit-daemon-service-type` from `(px services audio)` is the same service under its old name.

### Tailscale

Tailscale is a zero-config VPN built on WireGuard.

**Usage:**

```scheme
(use-modules (px services networking))

(service tailscale-service-type)
```

**After reconfiguration:**

```bash
tailscale up         # Authenticate and connect
tailscale status     # Check connection status
```

### NetworkManager dispatcher

Installs scripts into `/etc/NetworkManager/dispatcher.d`, which NetworkManager runs as root with `<interface> <action>` on every connection change (`up`, `down`, `dhcp4-change`, `connectivity-change`, ...). There is no declarative way to do this in Guix: `etc-service-type` can't write into `/etc/NetworkManager`, which NetworkManager owns, and a store symlink wouldn't work anyway because nm-dispatcher refuses scripts not owned by root, and with an unprivileged `guix-daemon` store files belong to the build user. The activation copies each script into place, root-owned 0755.

**Usage:**

```scheme
(use-modules (px services networking))

(service network-manager-dispatcher-service-type
         (list `("50-syncthing" ,(local-file "nm-dispatcher-syncthing"))
               `("pre-up.d/10-vpn" ,(program-file "vpn-up" #~(...)))))
```

Each entry is a name and a file-like. The name may carry one of the dispatcher's subdirectories (`pre-up.d`, `pre-down.d`, `no-wait.d`). The service is extensible, so other services can add scripts with `simple-service`:

```scheme
(simple-service 'my-hook network-manager-dispatcher-service-type
                (list `("60-my-hook" ,my-script)))
```

A script written in shell needs its interpreter on PATH or absolute. Wrapping it in a `program-file` that sets PATH from store packages and `execl`s bash keeps it independent of the system profile:

```scheme
(program-file "nm-dispatcher-syncthing"
  #~(begin
      (setenv "PATH" (string-append #$(file-append iptables "/sbin") ":"
                                    #$(file-append network-manager "/bin")))
      (apply execl #$(file-append bash "/bin/bash") "bash"
             #$(local-file "nm-dispatcher-syncthing")
             (cdr (command-line)))))
```

Removing an entry from the list does not delete the file on the next reconfigure; remove it by hand.

### vpnmux

Runs the [vpnmux](https://github.com/franzos/vpnmux) daemon, a control loop that keeps Mullvad and Tailscale from conflicting at the netfilter and DNS layer. It continuously reconciles the system to a desired provider state by driving `nft`, `mullvad`, and `tailscale`. The service wires those binaries via `VPNMUX_NFT`/`VPNMUX_MULLVAD`/`VPNMUX_TAILSCALE`, creates `/run/vpnmux` and `/var/lib/vpnmux`, and installs the `vpnmux` CLI into the system profile.

By default the activation creates a `vpnmux` system group and chowns the runtime dirs to `root:vpnmux` with mode `02770` (setgid, group rwx), so members of the group can drive `vpnmux set`/`status` without `sudo`. Set `group` to `""` to keep the dirs root-only.

**Usage:**

```scheme
(use-modules (px services networking))

(service vpnmux-service-type)

;; Verbose logging in the shepherd log
(service vpnmux-service-type
         (vpnmux-configuration
          (log-level "debug")))

;; Root-only CLI (sudo required for set/status)
(service vpnmux-service-type
         (vpnmux-configuration
          (group "")))
```

Add yourself to the `vpnmux` group to use the CLI without sudo.

**Configuration options:**

| Field | Default | Description |
|-------|---------|-------------|
| `vpnmux` | `vpnmux` | The vpnmux package to run |
| `nftables` | `nftables` | Package providing `nft` (`VPNMUX_NFT`) |
| `mullvad` | `mullvad-vpn-desktop` | Package providing the `mullvad` CLI (`VPNMUX_MULLVAD`) |
| `tailscale` | `tailscale` | Package providing the `tailscale` CLI (`VPNMUX_TAILSCALE`) |
| `log-level` | unset | When set, exported as `VPNMUX_LOG` (e.g. `"debug"`) |
| `group` | `"vpnmux"` | System group permitted to drive the CLI without sudo. Empty string keeps dirs root-only. Exported as `VPNMUX_GROUP`. |

**After reconfiguration:**

```bash
vpnmux status                 # Show current state (no sudo if in vpnmux group)
vpnmux set mullvad            # Desired: Mullvad only
vpnmux set tailscale          # Desired: Tailscale only
vpnmux set mullvad tailscale  # Both, coexisting
vpnmux set                    # Neither (empty set)
herd status vpnmux            # Daemon status
```

### Chrome policies

Writes a managed policy file for Google Chrome or Chromium. Both browsers read every `*.json` under their managed policy directory at launch and apply the union as enterprise policy, which is the only way to set these knobs system-wide without touching a profile. The default set turns off metrics, URL-keyed collection, geolocation, network prediction, the Privacy Sandbox trio and the various promotional and feedback surfaces, and keeps standard Safe Browsing and the security-only variations seed. It also sets `DefaultWebBluetoothGuardSetting` to 2: Chrome opens a BLE discovery scan at launch and never closes it, which stops the host from initiating LE connections, so bonded LE peripherals that idle out can no longer reconnect.

**Usage:**

```scheme
(use-modules (px services browser))

;; The defaults, for Google Chrome
(service chrome-policies-service-type)

;; Chromium instead
(service chrome-policies-service-type
         (chrome-policies-configuration
          (directory "/etc/chromium/policies/managed")))

;; Defaults plus a few of your own
(service chrome-policies-service-type
         (chrome-policies-configuration
          (policies (append %default-chrome-policies
                            '(("SyncDisabled" . #t)
                              ("URLBlocklist" . #("example.com")))))))
```

| Field | Default | Description |
|-------|---------|-------------|
| `directory` | `"/etc/opt/chrome/policies/managed"` | Managed policy directory, must be under `/etc` |
| `policies` | `%default-chrome-policies` | Alist of policy name to value; vectors for list-valued policies |

Policy names and values are documented at https://chromeenterprise.google/policies/. `chrome://policy` in the browser shows what was applied and flags anything it didn't understand.

The file lands through `etc-service-type`, so `/etc/opt` becomes a store symlink. A host that already has a real `/etc/opt` directory has to remove it first, or activation fails trying to symlink over it.

### AppArmor

Mounts `securityfs` and loads AppArmor profiles into the kernel with `apparmor_parser`, at boot and again on every reconfigure. Profiles are file-like objects and load straight from the store, so a profile change is a reconfigure away and never needs a copy under `/etc`. The service has no opinion about what the profiles confine.

The kernel must have AppArmor in its LSM stack — check with `cat /sys/module/apparmor/parameters/enabled` (`Y`) and add `apparmor` to the `lsm=` kernel argument if it isn't there.

The service defaults to px's `apparmor` 5.0.2 rather than the 4.1.2 in Guix, because 4.1.2 cannot emit `network_v9` policy. That matters for any profile that denies a unix socket by path: under 4.1.2 the rule blocks `open()` but not `connect()`, so the socket stays reachable and the rule looks like it works. Declare `abi <abi/5.0>,` in such a profile — 5.0.2 ships that feature file, and 4.1.2 fails loudly on it rather than compiling something weaker.

**Usage:**

```scheme
(use-modules (px services apparmor))

(service apparmor-service-type
         (apparmor-configuration
          (profiles (list (local-file "my-app.profile")))))
```

A profile attaches by executable path, which on Guix changes with every upgrade, so glob the store path:

```
abi <abi/5.0>,
include <tunables/global>

profile my-app /gnu/store/*-my-app-*/bin/my-app {
  include <abstractions/base>
  file,
  audit deny /run/dbus/system_bus_socket rw,
}
```

`deny` rules are **not** enforced in complain mode, whatever `aa-complain(8)` says — a profile carrying `flags=(complain)` denies nothing at all. Complain mode only logs what the allow rules missed, so a profile whose point is its denies has to run in enforce.

Check a profile before reconfiguring — `-b` points its `include` directives at the package's own policy:

```bash
P=$(guix build -L ~/git/panther -e '(@ (px packages apparmor) apparmor)')
$P/sbin/apparmor_parser -Q --config-file=/dev/null -b $P/etc/apparmor.d my-app.profile
```

**Configuration options:**

| Field | Default | Description |
|-------|---------|-------------|
| `package` | `apparmor` (px, 5.0.2) | The apparmor package providing the parser and tools |
| `profiles` | `'()` | List of file-like objects, each an AppArmor profile to load |

**After reconfiguration:**

```bash
sudo aa-status                                  # Which profiles are loaded, and in which mode
sudo herd status apparmor                       # The parser one-shot; stopped is its normal state
sudo herd status file-system-/sys/kernel/security
```

The `aa-*` tools and `apparmor_parser` live in `sbin`, not `bin`. Mode is set declaratively in the profile text, not with `aa-complain`/`aa-enforce` — store profiles are immutable, and the next reconfigure would undo the change anyway.

### USBGuard

Runs `usbguard-daemon` to enforce a USB device authorization policy — a whitelist for USB devices that blocks BadUSB-style attacks. The generated `usbguard-daemon.conf` lives in the store; rules are kept at `/etc/usbguard/rules.conf` so they can be updated without a reconfigure.

**Usage:**

```scheme
(use-modules (px services usbguard))

;; Default: block everything not explicitly allowed, only root can use IPC
(service usbguard-service-type)

;; Allow members of the 'usbguard' group to manage rules via the CLI
(service usbguard-service-type
         (usbguard-configuration
          (ipc-allowed-groups '("usbguard"))))
```

Add yourself to the `usbguard` group (created by the service) to use the CLI without sudo.

**First start:**

If there's no `/etc/usbguard/rules.conf` yet, the service generates one that allows the devices plugged in at that moment, so the default block policy doesn't lock you out of your own keyboard. Have only devices you trust plugged in, then review the file and trim anything you don't want whitelisted. An existing file is never changed.

To generate it again:

```bash
sudo sh -c 'usbguard generate-policy > /etc/usbguard/rules.conf'
sudo herd restart usbguard
```

**Managing rules without reconfiguring:**

```bash
# Via the CLI — daemon persists changes to /etc/usbguard/rules.conf
sudo usbguard list-devices
sudo usbguard allow-device <id> -p       # -p = permanent
sudo usbguard append-rule 'allow id 1d6b:0002'

# Or edit the file directly
sudo $EDITOR /etc/usbguard/rules.conf
sudo herd restart usbguard
```

Changing fields in `usbguard-configuration` (policy targets, IPC allow-lists, audit settings) *does* require `guix system reconfigure` — those are baked into the store config.

**Configuration options:**

| Field | Default | Description |
|-------|---------|-------------|
| `package` | `usbguard` | The usbguard package to use |
| `rule-file` | `"/etc/usbguard/rules.conf"` | Persistent rules file |
| `rule-folder` | `"/etc/usbguard/rules.d/"` | Directory of additional rule files |
| `implicit-policy-target` | `'block` | Action for devices not matching any rule (`'allow`, `'block`, `'reject`) |
| `present-device-policy` | `'apply-policy` | How to treat devices already connected at daemon start |
| `present-controller-policy` | `'keep` | Same, for USB controllers |
| `inserted-device-policy` | `'apply-policy` | How to treat newly-inserted devices |
| `authorized-default` | `'none` | Default authorization for new devices (`'none`, `'all`, `'keep`, `'internal`) |
| `device-manager-backend` | `'uevent` | Backend (`'uevent` or `'umockdev`) |
| `ipc-allowed-users` | `'("root")` | Users permitted to use the IPC interface |
| `ipc-allowed-groups` | `'()` | Groups permitted to use the IPC interface |
| `audit-backend` | `'FileAudit` | `'FileAudit` or `'LinuxAudit` |
| `audit-file-path` | `"/var/log/usbguard/usbguard-audit.log"` | Audit log location |
| `hide-pii?` | `#f` | Strip serial numbers and descriptor hashes from audit entries |
| `log-file` | `"/var/log/usbguard.log"` | Shepherd log file |
| `auto-start?` | `#t` | Start the daemon automatically at boot |

**Service management:**

```bash
herd status usbguard    # Check status
herd restart usbguard   # Reload after editing rules.conf by hand
```

**Hardening:** The daemon is launched with `-C` (drop capabilities after startup) and `-W` (seccomp syscall allowlist). The D-Bus configuration and Polkit action from the `usbguard` package are registered automatically, so `usbguard-dbus` and desktop front-ends work without extra wiring.

### OpenSnitch

Runs `opensnitchd`, the [OpenSnitch](https://github.com/evilsocket/opensnitch) application firewall, built from the fork at [franzos/opensnitch](https://github.com/franzos/opensnitch). The channel provides `opensnitch-daemon` and `opensnitch-ui` from that fork, the eBPF process monitor objects as kernel-specific packages (`opensnitch-ebpf-modules` for `linux-libre`, `opensnitch-ebpf-modules-nongnu` for the nonguix `linux`, and `opensnitch-ebpf-modules-for` to build them against any other kernel), and `opensnitch-service-type` in `(px services opensnitch)`.

The fork reports a process running from `/gnu/store/...` under the profile that links it: the system profile (`/run/current-system/profile/bin/curl`), or the process owner's `guix-home` or `guix-profile` profile under `/var/guix/profiles/per-user/<user>/`. A path rule written against that path keeps matching after an upgrade changes the store path. Only binaries linked from one of those profiles are covered; anything else is still reported by its store path.

**Usage:**

```scheme
(use-modules (px services opensnitch)
             ((px packages networking)
              #:select (opensnitch-ebpf-modules opensnitch-ui)))

(operating-system
  ;; ...
  (packages (cons opensnitch-ui %base-packages))
  (services
   (cons (service opensnitch-service-type
                  (opensnitch-configuration
                   (ebpf-modules opensnitch-ebpf-modules)))
         %base-services)))
```

On the nonguix kernel, use `opensnitch-ebpf-modules-nongnu` instead. For a custom kernel, `(opensnitch-ebpf-modules-for my-kernel "opensnitch-ebpf-modules-custom")` returns a package built against `my-kernel`.

**The eBPF modules must match the running kernel.** The objects only load into the kernel they were built for. A mismatch doesn't stop the daemon - it quietly falls back to the `/proc` monitor. Check `/var/log/opensnitchd.log` after a start: a failed load logs the warning `error starting ebpf monitor method`. With `(log-level 1)` the log also names the method in use, `Process monitor method ebpf` or `Process monitor method /proc`.

**Don't import `(gnu services opensnitch)` and `(px services opensnitch)` unqualified together.** Both export `opensnitch-configuration` and `opensnitch-service-type`, the last import wins, and with the Guix one winning the `ebpf-modules` field fails as unknown. `(use-service-modules ... opensnitch)` pulls in the Guix module, so leave `opensnitch` out of it.

**Configuration options:**

The px service takes every field of Guix's `opensnitch-configuration` (see the Guix manual), and changes these:

| Field | Default | Description |
|-------|---------|-------------|
| `opensnitch` | `opensnitch-daemon` (px, the fork) | The daemon package |
| `ebpf-modules` | `#f` | Package with the eBPF objects under `lib/opensnitchd/ebpf`, or `#f` to let the daemon search its default locations |

**Service management:**

```bash
sudo herd status opensnitch   # Check status
opensnitch-ui                 # Listens on unix:///tmp/osui.sock; the daemon connects to it
```

### AIDE

Runs an [AIDE](https://aide.github.io/) file integrity check on a schedule. The baseline database lives in a git repository under `/var/lib/aide`, so every accepted baseline stays on record, and each run appends its result to `/var/log/aide.log`. The baseline is never updated by the timer: review the diff, then run `aide-accept`, which the service puts on PATH.

The default rules watch `/etc`, `/boot` and every user's `~/.ssh` and `~/.gnupg`, and skip the store symlinks under `/etc` that change on every reconfigure, except those worth an alert, such as `/etc/guix/acl` and `/etc/guix/channels.scm`. They are tuned for Guix System: AIDE 0.19 rejects rules that don't start with `/`, and a negative rule beats any overlapping positive one, so the exceptions live inside the negative as a lookahead.

**Usage:**

```scheme
(use-modules (px services security))

;; Daily at 03:00 with the default rules
(service aide-service-type)

;; Your own rules, weekly
(service aide-service-type
         (aide-configuration
          (rules (local-file "aide.rules"))
          (schedule "0 3 * * 0")))
```

The `rules` file holds rule groups and rules only. The service generates the `aide.conf` around it, with `database_in`, `database_out` and `report_url` pointing at `state-directory`, and includes the rules file from there.

**Configuration options:**

| Field | Default | Description |
|-------|---------|-------------|
| `aide` | `aide` | The AIDE package |
| `rules` | `%default-aide-rules` | File-like with the rule groups and rules |
| `schedule` | `"0 3 * * *"` | Cron expression for the check |
| `state-directory` | `"/var/lib/aide"` | Baseline database, as a git repository |
| `log-file` | `"/var/log/aide.log"` | Results and diffs, rotated by the system log rotation |

**Day to day:**

```bash
sudo herd trigger aide        # run a check now
sudo tail -f /var/log/aide.log
sudo aide-accept              # show the changes, then ask to make them the new baseline
sudo git -C /var/lib/aide log # every baseline ever accepted
```

The first run initialises the baseline instead of checking. After that, a baseline that is missing or differs from the last commit is logged as an error, and nothing is checked. AIDE's exit codes 1 to 7 mean changes were found and are logged as a diff; 8 and above are errors.

### Lynis

Runs a [Lynis](https://cisofy.com/lynis/) system audit on a schedule and appends the hardening index, the number of warnings and suggestions, and the delta against the previous run to `/var/log/lynis.log`. The machine-readable reports and Lynis's own log stay under `/var/lib/lynis`.

**Usage:**

```scheme
(use-modules (px services security))

;; Mondays at 03:30
(service lynis-service-type)

(service lynis-service-type
         (lynis-configuration
          (schedule "0 4 1 * *")))
```

**Configuration options:**

| Field | Default | Description |
|-------|---------|-------------|
| `lynis` | `lynis` | The Lynis package |
| `schedule` | `"30 3 * * 1"` | Cron expression for the audit |
| `state-directory` | `"/var/lib/lynis"` | Current and previous report, Lynis log |
| `log-file` | `"/var/log/lynis.log"` | Summary and delta, rotated by the system log rotation |

```bash
sudo herd trigger lynis       # audit now
sudo tail -f /var/log/lynis.log
```

Lynis needs `awk`, `find`, `ps` and `sed` and silently skips tests when `sysctl` or `nft` are missing, so the service runs it with an explicit PATH rather than whatever root happens to have.

### pam-u2f

Puts `pam_u2f` in front of the existing auth stack of chosen PAM services, `sudo` by default, so a touch on a FIDO2/U2F key (YubiKey, Nitrokey, SoloKey) authenticates and anything else falls through to the password. The user-to-credential mappings are copied out of the store to `/etc/u2f_mappings`, root-owned 0400: pam_u2f rejects an authfile owned by anyone but root or the authenticating user, and with an unprivileged `guix-daemon` store files belong to the build user. That rejection is silent under `sufficient`, sudo just asks for the password, which is the failure this service exists to avoid.

**Register a key:**

```bash
pamu2fcfg -u alice -o pam://alice > u2f_mappings
# a second key: append its line
pamu2fcfg -u alice -o pam://alice -n >> u2f_mappings
```

The file holds public key material only and can live in your configuration repository. `-o` sets the origin; pass the same value to the service so the mapping keeps working if the host is renamed or the config is shared between hosts.

**Usage:**

```scheme
(use-modules (px services authentication))

(service pam-u2f-service-type
         (pam-u2f-configuration
          (mappings (local-file "u2f_mappings"))
          (relying-party "pam://alice")))

;; Also for login and the screen locker, and require the touch instead of
;; accepting it as sufficient
(service pam-u2f-service-type
         (pam-u2f-configuration
          (mappings (local-file "u2f_mappings"))
          (relying-party "pam://alice")
          (pam-services '("sudo" "login" "greetd" "swaylock"))
          (control "required")))
```

**Configuration options:**

| Field | Default | Description |
|-------|---------|-------------|
| `pam-u2f` | `pam-u2f` | The pam-u2f package, also provides `pamu2fcfg` |
| `mappings` | (required) | File-like with the `pamu2fcfg` output |
| `mappings-file` | `"/etc/u2f_mappings"` | Where it is installed; passed as `authfile`, must be absolute |
| `pam-services` | `'("sudo")` | PAM services that get the entry |
| `control` | `"sufficient"` | PAM control flag |
| `relying-party` | unset | Passed as `origin=`; unset means pam_u2f's `pam://<hostname>` |
| `user-presence?` | `#t` | Require a touch (`userpresence=1`) |
| `cue?` | `#t` | Prompt for the touch (`cue`) |
| `extra-options` | `'()` | Further pam_u2f options, verbatim |

Verify after reconfiguring, since a misread authfile looks exactly like a missing key:

```bash
sudo -k && sudo true   # should ask for a touch, not a password
```

`authfile` must stay absolute. A relative path resolves against the user's home directory, which would put sudo's authorization data in a user-writable file, and it makes pam_u2f drop privileges to read it; under linux-pam 1.7.2 that privilege drop is never undone when the real uid isn't 0, leaving sudo itself unprivileged.

### pam-fprintd

Puts `pam_fprintd` in front of the auth stack of `login` and `greetd`, so an enrolled fingerprint authenticates and the password remains the fallback. Pair it with Guix's `fprintd-service-type`, which runs the daemon; this service only wires PAM and puts `fprintd-enroll` on PATH.

**Usage:**

```scheme
(use-modules (gnu services authentication)
             (px services authentication))

(service fprintd-service-type)
(service pam-fprintd-service-type)

;; Unlock swaylock by fingerprint too
(service pam-fprintd-service-type
         (pam-fprintd-configuration
          (pam-services '("login" "greetd" "swaylock"))))
```

| Field | Default | Description |
|-------|---------|-------------|
| `fprintd` | `fprintd` | The fprintd package, also provides `fprintd-enroll` |
| `pam-services` | `'("login" "greetd")` | PAM services that get the entry |
| `control` | `"sufficient"` | PAM control flag |

```bash
fprintd-enroll    # once per finger
fprintd-verify
```

### wayvnc PAM

Installs `/etc/pam.d/wayvnc`, the policy [the wayvnc home service](#wayvnc) authenticates against when `enable-pam?` is on. wayvnc calls `pam_start` with that service name but ships no policy file, so without this the login falls through to Guix's deny-all `other` - closed, but useless.

`users` is mandatory and it's the reason the service exists: wayvnc passes the client-supplied user name straight to PAM without comparing it to anything, so on a stock policy any account on the machine gets in - and whoever gets in drives the session being shared, no matter whose password they used. The generated policy puts `pam_succeed_if` in front of `pam_unix` to stop that. Listing several accounts gives each of them that power over the others, so prefer a single name.

**Usage:**

```scheme
(use-modules (px services vnc))

(service wayvnc-pam-service-type
         (wayvnc-pam-configuration
          (users '("franz"))))

;; Tighter lockout
(service wayvnc-pam-service-type
         (wayvnc-pam-configuration
          (users '("franz"))
          (deny 3)
          (fail-interval 300)
          (unlock-time 1800)))
```

**Configuration options:**

| Field | Default | Description |
|-------|---------|-------------|
| `users` | (required) | Accounts allowed to authenticate against wayvnc |
| `deny` | `3` | Consecutive failures before the account is locked out |
| `fail-interval` | `900` | Window, in seconds, over which failures are counted |
| `unlock-time` | `600` | Seconds before a locked account may try again |
| `faillock-directory` | `"/var/lib/wayvnc/faillock"` | Directory holding the per-user failure tallies |

Two details in the generated policy are deliberate. The tally directory is `/var/lib/wayvnc/faillock`, not `pam_faillock`'s `/var/run/faillock` default: nothing on Guix creates that, and wayvnc runs unprivileged so it can't either, at which point the module reads the missing tally as "no failures yet" and lockout silently never happens. Activation creates it root-owned with one tally per listed account, owned `user:root` at 0660 - a directory the users could write to would let them plant tallies for each other.

Every module gets `nodelay`, because wayvnc calls PAM synchronously from its event loop and the two second failure delay would freeze capture and input for everyone connected. libpam applies the largest delay any module asks for, so it has to be off everywhere - upstream's own `wayvnc.pam` misses that and ends up with neither lockout nor a delay. Measured: ~2.1s for a rejection either way, against 3.5-4.3s with the delay left in.

**Inspecting lockouts:**

```bash
sudo faillock --dir /var/lib/wayvnc/faillock --user franz           # recorded failures
sudo faillock --dir /var/lib/wayvnc/faillock --user franz --reset   # clear them
sudo cat /etc/pam.d/wayvnc                                          # the generated policy
```

### NSS FHS

Symlinks the NSS (Network Security Services) libraries into `/usr/lib/nss`. Applications that `dlopen` NSS instead of linking against it usually hard-code the FHS paths and find nothing on Guix. Guix does the same thing for Dovecot, which hard-codes `/usr/lib/dovecot`.

The one that needs it here is `autofirma`: it walks a fixed list of directories looking for `libsoftokn3.so`, and without a hit it cannot read certificates out of the Firefox or Chromium key stores - signing then only works from a PKCS#12 file or a smart card. `/usr/lib/nss` is the first entry on that list a Guix system can populate.

The lookup wants `libsoftokn3.so`, the NSPR libraries and `libsqlite3.so` in one directory, so the service builds a union of the three packages rather than symlinking nss alone.

**Usage:**

```scheme
(use-modules (px services nss))

(service nss-fhs-service-type)
```

| Field | Default | Meaning |
| --- | --- | --- |
| `nss` | `nss` | Package providing `lib/nss` |
| `nspr` | `nspr` | Package providing the NSPR libraries |
| `sqlite` | `sqlite` | Package providing `libsqlite3.so` |

**Verifying:**

```bash
ls -l /usr/lib/nss                       # -> /gnu/store/...-nss-fhs
autofirmacl listaliases -store mozilla   # lists your Firefox/Chromium certificates
```

## Sandboxed Packages

Some packages have a `-sandboxed` variant that runs the same program inside [bubblewrap](https://github.com/containers/bubblewrap). The variant only holds launchers and desktop entries that point at the unmodified package, so nothing is compiled twice and it builds in seconds.

Inside the sandbox, the program gets:

- **An empty home** on a tmpfs, plus the paths its policy binds. Anything written elsewhere in home is gone when the program exits.
- **The store, read-only**, and the system, home and user profiles, so fonts, icons and locales resolve.
- **Its own namespaces** (PID, IPC, network, user). There's no network unless the policy allows it.
- **A directory shared by all its instances**, `$XDG_RUNTIME_DIR/app/<package>`, as `TMPDIR`. A second launch finds the running instance's socket there instead of starting another one. `/tmp` stays private to each instance.
- **A fixed list of environment variables**. Everything else is dropped, tokens included.
- **Its own terminal session**, so it can't push input into the terminal it was started from. Skipped when the kernel already refuses that (`dev.tty.legacy_tiocsti = 0`), so terminal programs keep resizing and job control.
- **No session bus**, unless the policy sets `dbus-rules`; then it gets a filtered one through `xdg-dbus-proxy`.

`guix search sandboxed` lists the variants; each one's policy is in `px/packages/sandboxed.scm`.

**Usage:**

```scheme
(use-modules (px packages sandboxed))

(packages (list papers-sandboxed vitrine-sandboxed))
```

Or `guix install papers-sandboxed`. Install the variant or the original, not both: they provide the same program names and desktop entries, and Guix builds the profile without an error and lets one of them win.

To run the original once, without changing your profile: `guix shell vitrine -- vitrine geo fetch`.

### Sandboxing another package

`sandboxed` from `(px sandbox)` takes any package and a policy, and returns the `-sandboxed` package. This is `vitrine` with a photo library outside `~/Pictures`:

```scheme
(use-modules (px sandbox)
             (px packages graphics))

(sandboxed vitrine
           (sandbox-policy
            (read-only-paths '(".config/vitrine" "/mnt/photos"))
            (writable-paths '(".local/share/vitrine" ".cache/vitrine"))
            (wayland? #t)
            (x11? #t)
            (gpu? #t)))
```

Everything is off by default, so `(sandboxed curl)` has no network and sees no files of yours.

| Field | Default | Meaning |
| --- | --- | --- |
| `read-only-paths` | `'()` | Paths bound read-only; relative ones are under `$HOME`, and a leading `$XDG_RUNTIME_DIR/` is expanded. Missing paths are skipped |
| `writable-paths` | `'()` | Directories bound writable; relative ones are under `$HOME`, and a leading `$XDG_RUNTIME_DIR/` is expanded. Created on the host before launch |
| `network?` | `#f` | Share the host network, with `/etc/resolv.conf`, `/etc/hosts` and `/etc/ssl` |
| `wayland?` | `#f` | Bind the Wayland socket, if there is one |
| `x11?` | `#f` | Bind the X11 socket of `$DISPLAY` and the `XAUTHORITY` file, unless the Wayland socket was bound. With `wayland?` this is the fallback for X11 sessions; on its own it's always X11 |
| `gpu?` | `#f` | Bind `/dev/dri` and the `/sys` entries Mesa needs to find the driver |
| `audio?` | `#f` | Bind the PulseAudio socket (served by `pipewire-pulse` on PipeWire systems). This allows recording as well as playback |
| `camera?` | `#f` | Bind the `/dev/video*` devices present at launch, and the `/sys` entries that describe them |
| `user-namespaces?` | `#f` | Let the program create user namespaces. Chromium and Electron need this for their own renderer sandbox |
| `ssh-agent?` | `#f` | Bind the `$SSH_AUTH_SOCK` socket, if there is one. The program can use the agent's keys, not read them |
| `file-arguments?` | `#f` | Bind files named on the command line (paths or `file://` URIs) read-only. Directories are skipped |
| `working-directory?` | `#f` | Bind the directory the program was started in, writable, and start there. Skipped, with a warning, when that is `$HOME` or a directory above it |
| `dbus-rules` | `'()` | `xdg-dbus-proxy` filter options. `%portal-settings-dbus-rules` allows the portal's settings interface and nothing else; `%portal-open-dbus-rules` opens files the program can read in your default app, or shows them in the file manager; `%portal-screencast-dbus-rules` allows screen and window capture, which the portal confirms with the user |

**Verifying:**

```bash
ls -A /proc/$(pgrep -n bwrap)/root/home/$USER   # what the newest sandbox sees of your home
cat ~/.guix-profile/share/sandbox/vitrine.scm   # the policy of the installed variant
```

The same data (original package, its output and the policy) is on the package as the `sandbox` property, so a package manager can show it before installing.

**Limits:**

- The kernel has to allow unprivileged user namespaces.
- The whole store is readable, not just the program's closure, and there's no seccomp filter.
- `anytype-sandboxed`, `appflowy-sandboxed`, `bitwarden-desktop-sandboxed`, `bruno-sandboxed`, `dbeaver-sandboxed`, `fractal-sandboxed`, `fragments-sandboxed`, `gajim-sandboxed`, `github-desktop-sandboxed`, `gitkraken-sandboxed`, `google-chrome-stable-sandboxed`, `komikku-sandboxed`, `nheko-sandboxed`, `slack-desktop-sandboxed`, `spotifast-sandboxed`, `tuba-sandboxed`, `ungoogled-chromium-sandboxed`: keep their logins in the keyring (`org.freedesktop.secrets`). The keyring doesn't tell programs apart, so each of these can read every unlocked entry in it, not only its own.
- On an X11 session the sandbox still covers files and network, but not the display: any X11 client can read the keyboard, the screen and the clipboard of every other one, and send them input.
- On a Wayland session it depends on the compositor. niri offers screen capture, clipboard access, and a virtual keyboard and pointer to every client that connects, sandboxed or not, so a program with `wayland?` can use them.
- An AppArmor profile that attaches to the original program by store path also confines it in the sandbox, and needs `flags=(attach_disconnected)` there; without it, the program can't reach its sockets.
- `zoom-sandboxed`, `vlc-sandboxed`, `kodi-sandboxed`, `blender-sandboxed`, `bitwig-studio-sandboxed`, `autofirma-sandboxed`, `hexchat-sandboxed`, `pidgin-sandboxed`: X11 only, because these builds have no working Wayland backend. A Wayland session needs Xwayland for them, and the X11 limit above applies.
- `zoom-sandboxed`, `kdenlive-sandboxed`: `~/.config/zoomus.conf` and `~/.config/kdenliverc` are bound read-only, so settings changed in the sandbox are gone when the program exits. Change them with the original.
- `vlc-sandboxed`, `blender-sandboxed`: no network, so no streams in VLC and no online extensions in Blender.
- `keepassxc-sandboxed`: databases have to be in `~/Passwords`; for another directory, build a variant as above. Don't run it next to an unsandboxed KeePassXC: neither sees the other, and the last one started takes over the browser integration socket.
- `papers-sandboxed`: the "Open" dialog only sees the sandbox, so pass the file on the command line or open it from your file manager. Links in a document don't open.
- `vitrine-sandboxed`: `vitrine faces fetch` and `vitrine geo fetch` need the network, so run those with the original. The external viewer and "show in file manager" don't work.

## System Configuration

This channel provides pre-configured building blocks for Guix system definitions. Import with:

```scheme
(use-modules (px system os))
```

### Packages

| Variable | Description |
|----------|-------------|
| `%os-base-packages` | Extends `%base-packages` with wpa-supplicant, libimobiledevice, neovim |
| `%os-desktop-packages` | Extends `%os-base-packages` with guix-gui (graphical Guix frontend) |
| `linux-module->nongnu` | `(px packages linux)`: rebuilds a Guix out-of-tree kernel module package against nonguix's `linux`, since a module only loads into the kernel it was built for |
| `v4l2loopback-linux-module-nongnu` | `v4l2loopback-linux-module` for the nongnu kernel, for `kernel-loadable-modules` |

### Services

| Variable | Description |
|----------|-------------|
| `%os-base-services` | Extends `%base-services` with panther channel and substitute servers |
| `%os-desktop-services` | Extends `%desktop-services` with panther channel and substitute servers |
| `%os-desktop-services-minimal` | Desktop services without login/display managers and audio (for custom greeter setups) |

### Operating Systems

| Variable | Description |
|----------|-------------|
| `%os-base` | Minimal OS with `%os-base-services` and `%os-base-packages`, the nonguix kernel, firmware and CPU microcode. No user account besides root, so add your own |

### When to Use What

- **Headless server**: Inherit `%os-base` and add a user account
- **Desktop with GDM/SDDM**: Inherit `%os-base`, use `%os-desktop-services`, and set `%os-desktop-packages`
- **Desktop with custom greeter** (greetd, etc.): Use `%os-desktop-services-minimal` to avoid conflicts

### Usage

Inherit from an OS definition and customize:

```scheme
(operating-system
  (inherit %os-base)
  (host-name "my-workstation")
  (timezone "Europe/Berlin")
  ;; Add your bootloader, file-systems, etc.
  (users (cons (user-account
                (name "alice")
                (group "users")
                (supplementary-groups '("wheel")))
               %base-user-accounts))
  (services
   (cons* (service dhcpcd-service-type)
          (service openssh-service-type
                   (openssh-configuration
                    (password-authentication? #f)
                    (authorized-keys
                     `(("alice" ,(local-file "alice.pub"))))))
          %os-base-services)))
```

New accounts have no password, and root's is empty until you set one. Log in as root on the console after the first boot and run `passwd` and `passwd alice`; `sudo` needs the second one.

Or use just the services/packages in your own OS:

```scheme
(operating-system
  ;; ...your configuration...
  (packages
   (cons* my-extra-package
          %os-base-packages))
  (services
   (modify-services %os-desktop-services-minimal
     (elogind-service-type config =>
       (elogind-configuration
         (inherit config)
         (handle-lid-switch 'suspend))))))
```

## Time Travel

When things break because of upstream changes, this will allow you to run a future guix commit, to fix and test the channel without updating the whole system.

Create a channels file that includes only the guix channel:

```scheme
(list (channel
        (name 'guix)
        (url "https://codeberg.org/guix/guix.git")
        (branch "master")
        ;; Specify commit
        (commit "dc1a77267f03e37b331c8597b066c5ee52a75445")
        (introduction
          (make-channel-introduction
            "9edb3f66fd807b096b48283debdcddccfea34bad"
            (openpgp-fingerprint
              "BBB0 2DDF 2CEA F6A8 0D1D  E643 A2A0 6DF2 A33A 54FA")))))
```

Spawn a shell for a clean environment:

```bash
guix shell --container --nesting --network openssl nss-certs coreutils guix
```

## Known Issues

- **Channel modules shadowed by system profile** ([bug #74396](https://issues.guix.gnu.org/74396)): After `guix pull`, new package versions may not be available until you also run `guix system reconfigure`. Workaround: keep system and user guix in sync, or use `guix time-machine -C ~/.config/guix/channels.scm -- shell <package>`.

## Upstream

Packages here may be upstreamed to Guix if they meet Guix's free software requirements. Please include me in the copyright notice if you do.
