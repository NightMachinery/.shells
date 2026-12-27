##
aliasfn tailscale-status tailscale status
##
function tailscaled-hardened-install {
    #: Run tailscaled as root from a root-owned copy, not from Homebrew's tree.
    #:
    #: WHY: `brew services start tailscale' makes launchd run
    #: /opt/homebrew/opt/tailscale/bin/tailscaled as root, but /opt/homebrew
    #: belongs to the user. Anything running as the user can replace that
    #: binary and get root at the next restart; a plain `brew upgrade' already
    #: did so silently (a daemon reporting 1.104.2 ran while 1.106.4 sat on
    #: disk). Its log also went to /opt/homebrew/var/log, where the user could
    #: plant a symlink for root to write through.
    #:
    #: So this installs, in one root step:
    #: - /usr/local/libexec/tailscaled, a copy of Homebrew's, re-signed ad hoc
    #:   (see [agfi:tailscale-firewall-allow-darwin]) and registered with ALF;
    #: - /Library/LaunchDaemons/com.night.tailscaled.plist, with ProcessType
    #:   Interactive (see [agfi:tailscale-fix-process-priority]) and its log in
    #:   /var/log;
    #: with Tailscale SSH switched off for good: TS_DISABLE_SSH_SERVER keeps
    #: its server from starting and refuses `tailscale set --ssh', so neither
    #: a program running as the user nor someone holding the Tailscale account
    #: can turn it on. SSH goes to launchers/tailnet-sshd/ instead (keys only);
    #: install that first, or you lock yourself out;
    #: and removes Homebrew's LaunchDaemon. State stays in /Library/Tailscale,
    #: so the node keeps its login.
    #:
    #: The restart drops every tailnet connection for a few seconds, including
    #: a Tailscale SSH session this runs from, so it runs detached.
    #:
    #: @warn `brew upgrade tailscale' no longer updates the daemon: re-run this
    #: afterwards (`--check' says when the copies differ). Never use
    #: `brew services' for tailscale again; it would put back the root job
    #: that runs the user-owned binary.
    #:
    #: @usage tailscaled-hardened-install          #: install or update (needs root)
    #: @usage tailscaled-hardened-install --check  #: report only; no root
    ##
    local check_p=''
    case "${1}" in
        --check) check_p=y ;;
        '') ;;
        *) ecerr "usage: $0 [--check]" ; return 2 ;;
    esac
    if [[ "${OSTYPE}" != darwin* ]] ; then
        ecerr "$0: macOS only"
        return 1
    fi

    local label=com.night.tailscaled
    local bin=/usr/local/libexec/tailscaled
    local plist="/Library/LaunchDaemons/${label}.plist"
    local log=/var/log/tailscaled.log
    local src
    src="$(command brew --prefix tailscale 2>/dev/null)/bin/tailscaled"
    if [[ ! -x "${src}" ]] ; then
        ecerr "$0: no Homebrew tailscaled at ${src}; brew install tailscale"
        return 1
    fi
    src="$(greadlink -f "${src}")" || return 1

    local tmp
    tmp="$(command mktemp -d -t tailscaled-hardened)" || return 1
    {
        local bin_new="${tmp}/tailscaled" plist_new="${tmp}/${label}.plist"
        command cp "${src}" "${bin_new}" || return 1
        #: An ad-hoc signature has no timestamp, so the same source signs to
        #: the same bytes and an unchanged install compares equal.
        command codesign --force --sign - --identifier com.tailscale.tailscaled "${bin_new}" 2>/dev/null || {
            ecerr "$0: codesign failed" ; return 1 }
        command cat > "${plist_new}" <<EOF
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
	<key>Label</key>
	<string>${label}</string>
	<key>ProgramArguments</key>
	<array>
		<string>${bin}</string>
	</array>
	<key>EnvironmentVariables</key>
	<dict>
		<key>TS_DISABLE_SSH_SERVER</key>
		<string>true</string>
	</dict>
	<key>RunAtLoad</key>
	<true/>
	<key>KeepAlive</key>
	<true/>
	<key>ProcessType</key>
	<string>Interactive</string>
	<key>StandardOutPath</key>
	<string>${log}</string>
	<key>StandardErrorPath</key>
	<string>${log}</string>
</dict>
</plist>
EOF

        local -a stale=()
        command cmp -s "${bin_new}" "${bin}" || stale+=( binary )
        command cmp -s "${plist_new}" "${plist}" || stale+=( plist )
        local p
        for p in "${bin}" "${plist}" ; do
            [[ -e "${p}" ]] || continue
            if [[ -L "${p}" ]] || command find "${p}" \( ! -user root -o -perm -020 -o -perm -002 \) -print -quit | command grep -q . ; then
                stale+=( "ownership of ${p}" )
            fi
        done
        local -a brew_plists=( /Library/LaunchDaemons/{sh.brew,homebrew.mxcl}.tailscale.plist(N) )
        (( ${#brew_plists} )) && stale+=( "Homebrew LaunchDaemon ${brew_plists[*]}" )

        if [[ -x "${bin}" ]] ; then
            ecgray "$0: installed $("${bin}" --version 2>/dev/null | head -n 1), Homebrew $("${src}" --version 2>/dev/null | head -n 1)"
        fi
        if (( ${#stale} == 0 )) ; then
            ecgray "$0: up to date"
            command launchctl print "system/${label}" 2>/dev/null | command grep -E '^\s*(state|pid) ='
            return 0
        fi
        if [[ -n "${check_p}" ]] ; then
            ecerr "$0: to install or fix: ${(j:, :)stale}"
            return 1
        fi

        ecgray "$0: installing (${(j:, :)stale}); one root step, then tailscaled restarts detached"
        local -a sudo_cmd=( ${(@f)"$(h-sudo-cmd)"} )
        #: Absolute paths only: root's environment is not ours to trust. The
        #: restart log lives in /var/log, which only root can write, so no
        #: planted symlink can redirect it.
        "${sudo_cmd[@]}" /bin/sh -c '
set -eu
label=$1 bin=$2 plist=$3
/bin/mkdir -p /usr/local/libexec
/usr/bin/install -o root -g wheel -m 755 "$4" "${bin}.new"
/bin/mv -f "${bin}.new" "${bin}"
/usr/bin/install -o root -g wheel -m 644 "$5" "${plist}"
fw=/usr/libexec/ApplicationFirewall/socketfilterfw
"${fw}" --add "${bin}" >/dev/null
"${fw}" --unblockapp "${bin}" >/dev/null
/usr/bin/perl -MPOSIX -e "exit 0 if fork; POSIX::setsid(); exec @ARGV or die" -- /bin/sh -c '"'"'
exec >/var/log/tailscaled-hardened-install.log 2>&1 </dev/null
label=$1 plist=$2
sleep 1
for old in sh.brew.tailscale homebrew.mxcl.tailscale ; do
    /bin/launchctl bootout "system/${old}" 2>/dev/null || true
    /bin/rm -f "/Library/LaunchDaemons/${old}.plist"
done
/bin/launchctl bootout "system/${label}" 2>/dev/null || true
#: A Homebrew tailscaled started by hand has no job to boot out.
/usr/bin/pkill -x -f "/opt/homebrew/(opt|Cellar)/tailscale(/[0-9.]+)?/bin/tailscaled" || true
sleep 1
for i in 1 2 3 4 5 6 7 8 9 10 ; do
    /bin/launchctl bootstrap system "${plist}" && exit 0
    sleep 2
done
exit 1'"'"' sh "${label}" "${plist}"
' tailscaled-hardened-install "${label}" "${bin}" "${plist}" "${bin_new}" "${plist_new}" || {
            ecerr "$0: the root step failed" ; return 1 }
        ecgray "$0: tailscaled is restarting; tailnet connections drop for a few seconds (log: /var/log/tailscaled-hardened-install.log)."
        ecgray "$0: then confirm with \`$0 --check' and \`tailscale status'."
    } always {
        #: The detached restart has already read what it needs; the binary and
        #: plist were copied into place before it started.
        command rm -rf -- "${tmp}"
    }
}

function tailscale-fix-process-priority {
    #: Make Homebrew's tailscaled an Interactive launchd job, so the shells it
    #: starts for Tailscale SSH run at full speed.
    #:
    #: WHY: the formula's LaunchDaemon sets no ProcessType, and launchd then
    #: applies light CPU and I/O limits to the job (see launchd.plist(5)). Every
    #: Tailscale SSH session is a child of tailscaled and inherits them, and so
    #: does a mosh-server started through it. Measured 2026-10 between two Macs:
    #: a CPU loop ran 5x slower over Tailscale SSH (2.93s against 0.59s
    #: locally), and an interactive zsh took 20s to start instead of 4.8s, which
    #: looked like `ssh HOST -t zsh' hanging.
    #:
    #: Applying it restarts tailscaled, dropping every tailnet connection for a
    #: few seconds, including a Tailscale SSH session you run this from. So the
    #: unload and reload run detached, in their own session, and the reload is
    #: retried: a Mac left with tailscaled unloaded would be off the tailnet.
    #:
    #: @warn Homebrew rewrites the plist on `brew services restart tailscale'
    #: and on upgrades, dropping the setting. Re-run this afterwards.
    #:
    #: @usage tailscale-fix-process-priority          #: set and reload (needs root)
    #: @usage tailscale-fix-process-priority --check  #: report only; no root
    ##
    if [[ -e /Library/LaunchDaemons/com.night.tailscaled.plist ]] ; then
        ecgray "$0: the hardened install already runs tailscaled as Interactive; see [agfi:tailscaled-hardened-install]"
        return 0
    fi
    local plist=( /Library/LaunchDaemons/{sh.brew,homebrew.mxcl}.tailscale.plist(N) )
    if (( ${#plist} != 1 )) ; then
        ecerr "$0: expected one Homebrew tailscale LaunchDaemon, found ${#plist}: ${plist[*]}"
        return 1
    fi
    plist="${plist[1]}"
    local label="${${plist:t}%.plist}"
    local pb=/usr/libexec/PlistBuddy current
    current="$("$pb" -c 'Print :ProcessType' "$plist" 2>/dev/null)"

    if [[ "$1" == '--check' ]] ; then
        ec "$0: ${plist}: ProcessType=${current:-<unset>}"
        #: The plist can say Interactive while launchd still runs the job it
        #: loaded before the edit; this line shows what is actually loaded.
        command launchctl print "system/${label}" 2>/dev/null | command grep -E 'spawn type'
        [[ "$current" == Interactive ]]
        return $?
    fi

    local sudo_cmd=( ${(@f)"$(h-sudo-cmd)"} )
    if [[ "$current" != Interactive ]] ; then
        if test -n "$current" ; then
            reval-ec "$sudo_cmd[@]" "$pb" -c 'Set :ProcessType Interactive' "$plist" @RET
        else
            reval-ec "$sudo_cmd[@]" "$pb" -c 'Add :ProcessType string Interactive' "$plist" @RET
        fi
    fi

    #: Fork, setsid, then exec: the parent returns at once, and the child is
    #: outside this (possibly Tailscale SSH) session when tailscaled goes down.
    #: Under /var/log, which only root can write: root opens this file, and a
    #: fixed name in /tmp could be a symlink planted to redirect that write.
    local log=/var/log/tailscale-fix-process-priority.log
    reval-ec "$sudo_cmd[@]" /usr/bin/perl -MPOSIX -e 'exit 0 if fork; POSIX::setsid(); exec @ARGV or die' -- \
        /bin/sh -c 'exec >"$3" 2>&1 < /dev/null
            sleep 1
            /bin/launchctl bootout "system/$1"
            for i in 1 2 3 4 5 6 7 8 9 10 ; do
                /bin/launchctl bootstrap system "$2" && exit 0
                sleep 2
            done
            exit 1' sh "$label" "$plist" "$log" @RET

    ecgray "$0: tailscaled is restarting; tailnet connections drop for a few seconds (log: ${log})."
    ecgray "$0: then confirm with \`$0 --check'."
}

function tailscale-firewall-allow-darwin {
    #: Register Homebrew's tailscaled with the macOS Application Firewall (ALF).
    #:
    #: WHY: like mosh-server (see [agfi:firewall-allow-mosh-darwin]), Homebrew's
    #: tailscaled is ad-hoc signed, so with the firewall on ALF silently drops
    #: its inbound WireGuard UDP. Nothing looks broken: Tailscale falls back to a
    #: DERP relay, `tailscale ping` reports "via DERP", and bulk transfers crawl
    #: (~2.7 MB/s between two Macs on the same LAN, 2026-10). Proven by sending
    #: UDP to two listeners on the same port range: Apple's signed python3
    #: received it, Homebrew's ad-hoc signed python3 did not.
    #:
    #: The App Store/standalone Tailscale.app is Developer ID signed and does not
    #: need this. The pf anchor is a separate layer; see
    #: [[NIGHTDIR:launchers/pf/install.org]].
    #:
    #: @warn Re-run after every `brew upgrade tailscale`: the registered path is
    #: the version-stamped Cellar binary.
    #:
    #: @warn Restart tailscaled afterwards (`sudo launchctl kickstart -k system/com.night.tailscaled`).
    #: Its UDP socket predates the registration and stays blocked: the daemon kept
    #: logging "netcheck: UDP is blocked" until restarted, then reported udp=true.
    #:
    #: Homebrew ships tailscaled only *linker*-signed (`Identifier=a.out`, flags
    #: adhoc,linker-signed), unlike mosh-server's full ad-hoc signature. On one
    #: Mac (2026-10) registering and restarting that binary changed nothing: ALF
    #: listed it as permitted, netcheck still said UDP was blocked. Re-signing it
    #: ad-hoc with a real identifier, then registering and restarting, fixed it.
    #: Another Mac receives UDP with the linker signature, so it is not always
    #: fatal; but the re-sign is cheap and harmless, so we do it whenever the
    #: binary is linker-signed. An upgrade brings the linker signature back.
    #:
    #: This does not help when one Mac is the Internet Sharing hotspot for the
    #: other: that host's tailscaled binds its UDP socket to the default-route
    #: interface (the uplink), so its packets to the peer's 192.168.2.x address
    #: leave through the uplink and are lost. The path stays on DERP, with no
    #: supported knob to change it (`TS_BIND_TO_INTERFACE_BY_ROUTE` skips the
    #: listening socket). Use a direct route for bulk data there; see
    #: [agfi:h-rsp-lan-route].
    #:
    #: @usage tailscale-firewall-allow-darwin                #: register (needs root)
    #: @usage tailscale-firewall-allow-darwin --check        #: ALF's claim only; no root
    #: @usage tailscale-firewall-allow-darwin --probe PEER   #: real test: is the path to PEER direct?
    ##
    if [[ "$1" == '--probe' ]] ; then
        local peer="$2"
        assert-args peer @RET

        #: `tailscale ping` keeps pinging until a direct path appears and exits
        #: non-zero if none does, so its status is the answer.
        reval-ec tailscale ping -c 10 "$peer"
        return $?
    fi

    local ts_sym="${commands[tailscaled]}"
    #: The hardened install registers its own root-owned copy; that is the
    #: binary that runs.
    [[ -x /usr/local/libexec/tailscaled ]] && ts_sym=/usr/local/libexec/tailscaled
    if test -z "$ts_sym" ; then
        ecerr "$0: tailscaled is not in PATH"
        return 1
    fi
    local ts_abs
    ts_abs="$(greadlink -f "$ts_sym")" @TRET

    if [[ "$1" == '--check' ]] ; then
        if command codesign -dv "$ts_abs" 2>&1 | command grep -q -- 'linker-signed' ; then
            ecgray "$0: ${ts_abs} is still only linker-signed; registering re-signs it first."
        fi
        if h-firewall-allow-app-darwin --check "$0" "$ts_sym" "$ts_abs" ; then
            ec "$0: That is ALF's claim, not proof; \`--probe PEER\` tests the actual path."
            return 0
        else
            ecerr "$0: run \`${0}\` to register it (peers will relay through DERP until you do)."
            return 1
        fi
    fi

    if command codesign -dv "$ts_abs" 2>&1 | command grep -q -- 'linker-signed' ; then
        local sudo_cmd=( ${(@f)"$(h-sudo-cmd)"} )
        reval-ec "$sudo_cmd[@]" /usr/bin/codesign --force --sign - --identifier com.tailscale.tailscaled "$ts_abs" @RET
    fi

    h-firewall-allow-app-darwin "$0" "$ts_sym" "$ts_abs" @RET

    tailscale-firewall-allow-darwin --check
    ecgray "$0: now restart tailscaled (\`sudo launchctl kickstart -k system/com.night.tailscaled\`); its existing socket stays blocked until then."
    ecgray "$0: for real proof, run \`$0 --probe PEER\` with a peer on the same network."
}
##
