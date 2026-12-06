#!/usr/bin/env zsh
# Install (or remove) the pf ruleset that denies inbound traffic from public
# source addresses, plus the self-healing LaunchDaemon that re-applies it at
# boot and after macOS updates.
#
#   ./install-publicnet-pf.zsh                # install; leaves IPv6 alone
#   ./install-publicnet-pf.zsh --no-ipv6      # also disable IPv6 on the wired service
#   ./install-publicnet-pf.zsh --ipv6         # explicitly keep IPv6 (the default)
#   ./install-publicnet-pf.zsh --tailscale    # allow inbound from 100.64.0.0/10
#   ./install-publicnet-pf.zsh --no-tailscale # do not
#   ./install-publicnet-pf.zsh --uninstall
#   ./install-publicnet-pf.zsh --check        # report state, change nothing
#
# Also installs the strict-mode ruleset next to the normal one, root-owned:
# /etc/pf.anchors/com.user.publicnet.strict. `publicnet-strict on|off|status'
# (zshlang/auto-load/others/publicnet-pf.zsh) switches between the two. See
# com.user.publicnet.strict for what strict mode trusts.
#
# --tailscale has NO DEFAULT. Left unset, the script asks; with no terminal to
# ask on it answers no, because widening the filter is not something to do
# silently. See com.user.publicnet.tailscale for what it allows and why.
#
# IPv6 is left enabled by default: the ruleset filters on source address and
# covers both families, so a public v6 peer is already blocked. Disabling v6
# only additionally covers the window where pf is not loaded -- early boot, or
# after a manual `pfctl -d`.
#
# Escape hatch if anything goes wrong: sudo pfctl -d
#
# Run as your normal user, NOT with sudo -- the script elevates only the
# individual commands that need it, and running the whole thing as root would
# resolve ~ to /var/root.

emulate -L zsh
set -o pipefail

ANCHOR_NAME='com.user.publicnet'
SRC_DIR="${0:A:h}"
ANCHOR_SRC="${SRC_DIR}/${ANCHOR_NAME}"
ANCHOR_DST="/etc/pf.anchors/${ANCHOR_NAME}"
PLIST_SRC="${SRC_DIR}/${ANCHOR_NAME}.pf.plist"
PLIST_DST="/Library/LaunchDaemons/${ANCHOR_NAME}.pf.plist"
BOOT_SRC="${SRC_DIR}/publicnet-pf-boot.sh"
BOOT_DST="/usr/local/libexec/publicnet-pf-boot.sh"
ANCHOR_MASTER="/usr/local/libexec/${ANCHOR_NAME}.anchor"
PF_CONF='/etc/pf.conf'
V6_SERVICE='USB 10/100/1000 LAN'
EXPECTED_IF='en10'
TAILNET_SRC="${SRC_DIR}/${ANCHOR_NAME}.tailscale"
STRICT_SRC="${SRC_DIR}/${ANCHOR_NAME}.strict"
STRICT_DST="/etc/pf.anchors/${ANCHOR_NAME}.strict"
DISABLE_V6=0   # default: leave IPv6 alone; --no-ipv6 turns it off
TAILSCALE=''   # NO DEFAULT: '' means unresolved, so "not asked" stays
               # distinguishable from "no". _resolve_tailscale settles it.
ASSEMBLED=''   # temp file: base anchor + optionally the tailscale fragment
ASSEMBLED_STRICT=''  # temp file: the same, private-trust block made strict

# --- output helpers -----------------------------------------------------------
_info() { print -r -- "  $*" }
_step() { print -r -- $'\n''=> '"$*" }
_warn() { print -ru2 -- "!! $*" }
_die()  { print -ru2 -- "!! $*"$'\n''!! aborted; nothing further changed.'; exit 1 }

# --- sudo: prompt once, then keep the timestamp warm --------------------------
# sudo caches credentials for ~5 minutes per tty. `sudo -v` up front means one
# password prompt; the background refresher covers scripts that run longer.
_sudo_setup() {
    (( EUID == 0 )) && _die "run this as your normal user, not with sudo."
    _info 'requesting sudo (one prompt, then cached)...'
    sudo -v || _die 'sudo authentication failed.'
    ( while true ; do sudo -n true 2>/dev/null; sleep 45; kill -0 $$ 2>/dev/null || exit; done ) &
    SUDO_KEEPALIVE_PID=$!
    # One trap, extended rather than duplicated: a second `trap ... EXIT'
    # REPLACES this one instead of adding to it, which would leak $ASSEMBLED.
    trap '[[ -n $SUDO_KEEPALIVE_PID ]] && kill $SUDO_KEEPALIVE_PID 2>/dev/null
          [[ -n $ASSEMBLED ]] && rm -f $ASSEMBLED
          [[ -n $ASSEMBLED_STRICT ]] && rm -f $ASSEMBLED_STRICT' EXIT INT TERM
}

# --- tailscale: an explicit choice, never an assumed one ----------------------
# Tailscale addresses live in 100.64.0.0/10 (RFC 6598 CGNAT), which is not
# RFC1918, so the base ruleset drops inbound tailnet traffic. Allowing it is
# opt-in and has no default: unset means ask, and with no terminal the answer is
# no. Widening a firewall is not something to do silently on a machine nobody is
# watching.
_resolve_tailscale() {
    if [[ -n $TAILSCALE ]] ; then
        if (( TAILSCALE )) ; then
            _info 'allowed by --tailscale.'
        else
            _info 'blocked by --no-tailscale.'
        fi
        return 0
    fi

    if [[ ! -t 0 ]] ; then
        TAILSCALE=0
        _warn 'no terminal to ask on, so the Tailscale range stays BLOCKED.'
        _warn 'inbound tailnet services will not reach this host -- mosh will hang'
        _warn 'with "Nothing received from server on UDP port 600xx". Pass'
        _warn '--tailscale (or --no-tailscale to silence this) when scripting.'
        return 0
    fi

    _info 'Allow inbound traffic from the Tailscale range, 100.64.0.0/10?'
    _info ''
    _info '  Needed by anything that genuinely crosses pf, such as mosh.'
    _info '  Tailscale SSH does NOT need it -- tailscaled terminates that inside'
    _info '  its own netstack, so it works either way and proves nothing here.'
    _info '  Both ends of the rule must be tailnet addresses, so a forged CGNAT'
    _info '  source aimed at our public address still does not match.'
    _info "  Full argument, and the CGNAT-uplink caveat: ${TAILNET_SRC:t}"
    _info ''
    _info '  Answer no if you do not use Tailscale on this machine.'
    if read -q '?   allow the Tailscale range? [y/N] ' ; then
        TAILSCALE=1
    else
        TAILSCALE=0
    fi
    print
}

# --- assembling the anchor ----------------------------------------------------
# The installed anchor is the base file plus, if chosen, the tailscale fragment.
# Everything downstream uses this assembled copy: the dry run, /etc/pf.anchors,
# and the master copy under /usr/local/libexec that publicnet-pf-boot.sh heals
# from. That last one is why the choice survives reboots and macOS updates
# without the boot script needing to know this option exists.
_assemble_anchor() {
    ASSEMBLED="$(mktemp -t publicnet-anchor)" || _die 'mktemp failed.'
    cat "$ANCHOR_SRC" > "$ASSEMBLED" || _die "could not read ${ANCHOR_SRC}"
    if (( TAILSCALE )) ; then
        [[ -f $TAILNET_SRC ]] || _die "missing ${TAILNET_SRC}"
        print >> "$ASSEMBLED"
        cat "$TAILNET_SRC" >> "$ASSEMBLED" || _die "could not read ${TAILNET_SRC}"
        _info "base + ${TAILNET_SRC:t}"
    else
        _info 'base only; the Tailscale range is not allowed.'
    fi
    chmod 644 "$ASSEMBLED"
}

# The strict ruleset is generated from the same base file, so the two cannot
# drift: the block between the private-trust markers is swapped for
# com.user.publicnet.strict, and everything else (pass out, the DHCP and ND
# bootstrap, urpf, needfrag) is byte for byte the normal ruleset. The Tailscale
# fragment is appended exactly as for the normal one.
_assemble_strict() {
    [[ -f $STRICT_SRC ]] || _die "missing ${STRICT_SRC}"
    ASSEMBLED_STRICT="$(mktemp -t publicnet-anchor-strict)" || _die 'mktemp failed.'
    awk -v frag="$STRICT_SRC" '
        /^# >>> private-trust/ {
            opened++
            while ((getline line < frag) > 0) print line
            close(frag)
            skip = 1
            next
        }
        /^# <<< private-trust/ { closed++ ; skip = 0 ; next }
        !skip { print }
        END { if (opened != 1 || closed != 1 || skip) exit 3 }
    ' "$ANCHOR_SRC" > "$ASSEMBLED_STRICT" \
        || _die "${ANCHOR_SRC:t} needs exactly one pair of private-trust markers."
    if (( TAILSCALE )) ; then
        print >> "$ASSEMBLED_STRICT"
        cat "$TAILNET_SRC" >> "$ASSEMBLED_STRICT" || _die "could not read ${TAILNET_SRC}"
    fi
    chmod 644 "$ASSEMBLED_STRICT"
    _info "strict: base with ${STRICT_SRC:t} in place of the private-trust block"
}

# --- ruleset validation -------------------------------------------------------
# pfctl is not trustworthy on exit status alone: a typo such as
# "icmp6-type packettoobig" makes it print "unknown icmp6-type" and still exit
# 0, so a broken rule would be silently dropped from the loaded set. Treat any
# diagnostic that is not the routine -f warning as a failure.
_pf_check() {
    local file="$1" out rc
    out="$(sudo pfctl -n -f "$file" 2>&1)" ; rc=$?
    out="$(print -r -- "$out" \
        | grep -viE 'could result in flushing|present in the main ruleset|see /etc/pf\.conf' \
        | grep -vE '^[[:space:]]*$')"
    if (( rc != 0 )) || [[ -n $out ]] ; then
        [[ -n $out ]] && print -ru2 -- "$out"
        return 1
    fi
    return 0
}

# --- checks -------------------------------------------------------------------
_report_state() {
    _step 'current state'
    local pf_state
    pf_state="$(sudo pfctl -s info 2>/dev/null | head -1)"
    _info "pf:            ${pf_state:-unknown}"
    if grep -q "$ANCHOR_NAME" "$PF_CONF" 2>/dev/null ; then
        _info "pf.conf hook:  present"
    else
        _info "pf.conf hook:  ABSENT (rules are not being enforced)"
    fi
    [[ -f $ANCHOR_DST ]] && _info "anchor file:   installed" || _info "anchor file:   absent"
    [[ -f $STRICT_DST ]] && _info "strict file:   installed" || _info "strict file:   absent"
    if sudo pfctl -a "$ANCHOR_NAME" -s rules 2>/dev/null | grep -qE '^pass in on bridge10[0-9] ' ; then
        _info "mode:          STRICT (publicnet-strict off, or a reboot, returns to normal)"
    else
        _info "mode:          normal"
    fi
    [[ -f $PLIST_DST  ]] && _info "launchdaemon:  installed" || _info "launchdaemon:  absent"

    # Read this from the LOADED rules, not from the file on disk: what is
    # installed and what pf is actually enforcing can differ.
    local ts
    ts="$(sudo pfctl -a "$ANCHOR_NAME" -s rules 2>/dev/null | grep -c '100\.64\.0\.0/10')"
    if (( ${ts:-0} > 0 )) ; then
        _info "tailnet v4:    allowed (100.64.0.0/10)"
    else
        _info "tailnet v4:    blocked"
    fi
    _info "tailnet v6:    allowed, via the base fc00::/7 rule; --no-tailscale does not change this"

    local v6
    v6="$(ifconfig "$EXPECTED_IF" 2>/dev/null | grep -c 'inet6 2001')"
    _info "public IPv6:   ${v6} address(es) on ${EXPECTED_IF}"

    _step 'listeners on publicly reachable addresses'
    local pub
    pub="$(lsof -nP -iTCP -sTCP:LISTEN 2>/dev/null \
        | awk 'NR>1 && $9 !~ /^(127\.0\.0\.1|\[::1\]|192\.168\.)/ {print "  " $9, $1}' | sort -u)"
    if [[ -n $pub ]] ; then print -r -- "$pub" ; else _info 'none' ; fi
}

_verify_interface() {
    # The ruleset is default-deny inbound on every interface, so it does not
    # care which one carries the public address and keeps working when this
    # machine moves to a phone hotspot or another network. Nothing to validate
    # about the uplink; just report it.
    local actual
    actual="$(route -n get default 2>/dev/null | awk '/interface:/{print $2}')"
    _info "default route via ${actual:-unknown} (ruleset is interface-agnostic, so this is informational)"

    # The local allow-list does name interfaces. If Internet Sharing is on but
    # its bridge is missing or renamed, hotspot clients would be cut off.
    local sharing_on
    sharing_on="$(defaults read /Library/Preferences/SystemConfiguration/com.apple.nat NAT 2>/dev/null | awk '/Enabled/{print $3}' | tr -d ';' | grep -c '^1$')"
    if (( sharing_on > 0 )) ; then
        if ifconfig bridge100 >/dev/null 2>&1 ; then
            _info 'Internet Sharing is on and bridge100 exists; hotspot clients stay allowed.'
        else
            _warn 'Internet Sharing appears enabled but bridge100 is missing.'
            _warn "check its interface name and adjust the 'pass in on bridge100' line in ${ANCHOR_SRC}."
            read -q '?   continue anyway? [y/N] ' || { print; _die 'stopped.' }
            print
        fi
    else
        _info 'Internet Sharing is off; the bridge100/ap1 allow rules simply will not match.'
    fi
}

# --- install ------------------------------------------------------------------
_install() {
    [[ -f $ANCHOR_SRC ]] || _die "missing ${ANCHOR_SRC}"
    [[ -f $PLIST_SRC  ]] || _die "missing ${PLIST_SRC}"

    # Asked before sudo, so all the interaction happens up front.
    _step 'Tailscale'
    _resolve_tailscale

    _sudo_setup
    _step 'sanity checks'
    _verify_interface

    _step 'assembling the anchor'
    _assemble_anchor
    _assemble_strict

    _step 'parsing the ruleset before touching anything'
    _pf_check "$ASSEMBLED" || _die 'the anchor does not parse.'
    _pf_check "$ASSEMBLED_STRICT" || _die 'the strict anchor does not parse.'
    _info 'both anchors parse cleanly.'

    _step 'installing anchor file'
    sudo cp "$ASSEMBLED" "$ANCHOR_DST" || _die 'copy failed.'
    sudo chown root:wheel "$ANCHOR_DST"
    sudo chmod 644 "$ANCHOR_DST"
    _info "$ANCHOR_DST"
    # Root-owned like the normal one: `publicnet-strict on' loads it into pf,
    # so a user-writable copy would let any process running as $USER rewrite
    # the firewall the next time strict mode is switched on.
    sudo cp "$ASSEMBLED_STRICT" "$STRICT_DST" || _die 'copy failed.'
    sudo chown root:wheel "$STRICT_DST"
    sudo chmod 644 "$STRICT_DST"
    _info "$STRICT_DST (not loaded; publicnet-strict on loads it)"

    _step 'hooking it into pf.conf'
    if grep -q "$ANCHOR_NAME" "$PF_CONF" ; then
        _info 'already referenced; leaving pf.conf alone (idempotent).'
    else
        local backup="${PF_CONF}.bak-$(date +%Y%m%d-%H%M%S)"
        sudo cp "$PF_CONF" "$backup" || _die 'could not back up pf.conf.'
        _info "backed up to ${backup}"
        # Appended, so these land after the com.apple anchors. Order matters.
        printf '\nanchor "%s"\nload anchor "%s" from "%s"\n' \
            "$ANCHOR_NAME" "$ANCHOR_NAME" "$ANCHOR_DST" \
            | sudo tee -a "$PF_CONF" >/dev/null || _die 'could not append to pf.conf.'
        _info 'anchor lines appended.'
    fi

    _step 'dry run of the combined ruleset'
    _pf_check "$PF_CONF" \
        || _die "combined ruleset failed to parse. Restore with: sudo cp ${PF_CONF}.bak-* ${PF_CONF}"
    _info 'combined ruleset parses cleanly.'

    _step 'loading (pfctl -E keeps a reference count so Internet Sharing coexists)'
    sudo pfctl -E -f "$PF_CONF" 2>&1 | grep -viE 'could result in flushing|see /etc/pf.conf' >&2
    _info 'loaded.'

    _step 'active rules in the anchor'
    sudo pfctl -a "$ANCHOR_NAME" -s rules 2>/dev/null | sed 's/^/  /'

    _step 'installing self-healing boot script'
    # root:wheel 755 in a root-owned directory is not optional: the LaunchDaemon
    # runs this as root, so a user-writable copy would be a privilege-escalation
    # path for anything running as $USER.
    sudo mkdir -p "${BOOT_DST:h}"
    sudo cp "$BOOT_SRC" "$BOOT_DST" || _die 'copy failed.'
    sudo chown root:wheel "$BOOT_DST"
    sudo chmod 755 "$BOOT_DST"
    # Master copy of the anchor, so the boot script can restore it if
    # /etc/pf.anchors is ever cleared.
    sudo cp "$ASSEMBLED" "$ANCHOR_MASTER" || _die 'copy failed.'
    sudo chown root:wheel "$ANCHOR_MASTER"
    sudo chmod 644 "$ANCHOR_MASTER"
    _info "$BOOT_DST (root:wheel 755)"
    _info "$ANCHOR_MASTER"

    _step 'installing LaunchDaemon so this survives reboots and OS updates'
    sudo cp "$PLIST_SRC" "$PLIST_DST" || _die 'copy failed.'
    sudo chown root:wheel "$PLIST_DST"
    sudo chmod 644 "$PLIST_DST"
    sudo launchctl unload "$PLIST_DST" 2>/dev/null
    sudo launchctl load -w "$PLIST_DST" || _warn 'launchctl load failed; rules apply now but not after reboot.'
    _info "$PLIST_DST"
    _info 'watches /etc/pf.conf, so an OS update that strips the anchor is repaired automatically.'

    if (( ! DISABLE_V6 )) ; then
        _step 'leaving IPv6 enabled (default; --no-ipv6 to disable)'
        _info 'the ruleset filters by source address across both families, so public'
        _info 'v6 peers are already denied. Disabling v6 would only additionally cover'
        _info 'the window where pf is not loaded (early boot, or after pfctl -d).'
    else
        _step "disabling IPv6 on '${V6_SERVICE}'"
        # Opt-in via --no-ipv6, because pf already denies public v6 peers by
        # source address. Worth it only if you do not need v6 on this service:
        # it additionally covers the window where pf is not loaded at all.
        sudo networksetup -setv6off "$V6_SERVICE" \
            || _warn 'setv6off failed; check the name with: networksetup -listallnetworkservices'
        sleep 2
        if ifconfig "$EXPECTED_IF" 2>/dev/null | grep -q 'inet6 2001' ; then
            _warn 'public IPv6 addresses still present; they may take a moment to clear.'
        else
            _info 'public IPv6 addresses gone.'
        fi
    fi

    _step 'connectivity check'
    local code
    code="$(curl -sS -o /dev/null -w '%{http_code}' --max-time 15 https://example.com 2>/dev/null)"
    if [[ $code == 200 ]] ; then
        _info 'outbound HTTPS works.'
    else
        _warn "outbound check returned '${code}'. If the network is dead, run: sudo pfctl -d"
    fi

    _report_state
    print -r -- $'\n''Done. Verify the hotspot from your phone, then reboot once to confirm persistence.'
    print -r -- 'Escape hatch: sudo pfctl -d'
}

# --- uninstall ----------------------------------------------------------------
_uninstall() {
    _sudo_setup

    _step 'disabling pf'
    sudo pfctl -d 2>/dev/null; _info 'pf disabled.'

    _step 'removing LaunchDaemon'
    if [[ -f $PLIST_DST ]] ; then
        sudo launchctl unload -w "$PLIST_DST" 2>/dev/null
        sudo rm -f "$PLIST_DST"
        _info 'removed.'
    else
        _info 'not installed.'
    fi

    _step 'restoring pf.conf'
    local newest
    newest="$(ls -t ${PF_CONF}.bak-* 2>/dev/null | head -1)"
    if [[ -n $newest ]] ; then
        sudo cp "$newest" "$PF_CONF"
        _info "restored from ${newest}"
    else
        _warn "no backup found; strip the '${ANCHOR_NAME}' lines from ${PF_CONF} by hand."
    fi

    _step 'removing anchor file'
    sudo rm -f "$ANCHOR_DST" "$STRICT_DST" "$BOOT_DST" "$ANCHOR_MASTER" && _info "removed both anchors, boot script and master copy."

    _step "re-enabling IPv6 on '${V6_SERVICE}'"
    sudo networksetup -setv6automatic "$V6_SERVICE" && _info 'IPv6 set back to automatic.'

    _report_state
    print -r -- $'\n''Uninstalled. Note that your services are still bound narrowly -- that is the'
    print -r -- 'primary protection and is unaffected by removing pf.'
}

# --- main ---------------------------------------------------------------------
while (( $# )) ; do
    case "$1" in
        --ipv6)          DISABLE_V6=0; shift ;;
        --no-ipv6)       DISABLE_V6=1; shift ;;
        --tailscale)     TAILSCALE=1;  shift ;;
        --no-tailscale)  TAILSCALE=0;  shift ;;
        *) ACTION="$1"; shift ;;
    esac
done

case "${ACTION:-install}" in
    install|'')  _install ;;
    --uninstall) _uninstall ;;
    --check)     _sudo_setup; _report_state ;;
    *)           print -ru2 -- "usage: ${0:t} [install|--uninstall|--check] [--ipv6|--no-ipv6] [--tailscale|--no-tailscale]"; exit 2 ;;
esac
