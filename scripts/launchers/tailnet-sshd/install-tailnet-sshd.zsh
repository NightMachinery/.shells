#!/usr/bin/env zsh
# Run Apple's sshd as the current user, reachable only on this Mac's Tailscale
# addresses, port 7122, public keys only. It replaces Tailscale SSH, which
# trusts the device and so lets in every app on a phone.
#
#   ./install-tailnet-sshd.zsh              # install / re-install (idempotent)
#   ./install-tailnet-sshd.zsh --uninstall  # stops it; keeps keys and settings
#   ./install-tailnet-sshd.zsh --check
#   ./install-tailnet-sshd.zsh --launcher   # start sshd through tailnet-sshd.c
#
# --launcher is for a Mac where SSH logins get "Operation not permitted" in
# ~/Documents and macOS never asks. Later re-installs keep the launcher, and do
# not rebuild it: a rebuilt one would have to be allowed again.
#
# Allow a client: from it, while it can still get in some other way,
#   ssh-copy-id -t .config/tailnet-sshd/authorized_keys -i KEY.pub THIS_MAC
# ~/.ssh/authorized_keys is deliberately not consulted.
#
# Run as your normal user, no sudo: a login can only ever become this user.
# It runs while you are logged in to the desktop. Not directly in launchers/,
# whose executables run at every boot. Re-run after a macOS upgrade, so that
# key types the new ssh knows get switched on.

emulate -L zsh
set -o pipefail
umask 077

label='com.user.tailnet-sshd'
port=7122
dir="${HOME}/.config/tailnet-sshd"
conf="${dir}/sshd_config"
log="${HOME}/Library/Logs/tailnet-sshd.log"
plist="${HOME}/Library/LaunchAgents/${label}.plist"
domain="gui/$(id -u)"
hybrid='ssh-mldsa44-ed25519'
launcher="${HOME}/.local/libexec/tailnet-sshd"

die() { print -ru2 -- "$*" ; exit 1 }
(( EUID == 0 )) && die 'Run this as your normal user.'

case "${1:-}" in
    --check)
        launchctl print "${domain}/${label}" 2>/dev/null | command grep -E '^\s+(state|pid|last exit code) =' ||
            print -r -- 'not loaded'
        command netstat -anp tcp | command awk -v p=".${port}" '$NF=="LISTEN" && substr($4,length($4)-length(p)+1)==p {print "listening on", $4}'
        exit 0 ;;
    --uninstall)
        launchctl bootout "${domain}/${label}" 2>/dev/null
        command rm -f -- "$plist"
        exit 0 ;;
    --launcher)
        if [[ ! -x "$launcher" ]] ; then
            command mkdir -p -- "${launcher:h}"
            /usr/bin/clang -Os -Wall -Wextra -Werror -o "$launcher" "${0:A:h}/tailnet-sshd.c" &&
                /usr/bin/codesign --force --sign - --identifier "$label" "$launcher" ||
                { command rm -f -- "$launcher" ; die 'could not build the launcher' }
        fi ;;
    '') ;;
    *) die "unknown argument: ${1}" ;;
esac

addrs=( ${(f)"$(tailscale ip 2>/dev/null)"} )
(( ${#addrs} )) || die 'Tailscale has no address on this Mac.'

command mkdir -p -- "$dir" "${log:h}" "${plist:h}"
command touch -- "${dir}/authorized_keys"

algos='ecdsa-sha2-nistp384'
[[ -e "${dir}/host_ecdsa" ]] || /usr/bin/ssh-keygen -q -t ecdsa -b 384 -N '' -C '' -f "${dir}/host_ecdsa" || die 'no host key'
hostkeys="HostKey ${dir}/host_ecdsa"
if /usr/bin/ssh -Q key | command grep -qx -- "$hybrid" ; then
    [[ -e "${dir}/host_hybrid" ]] || /usr/bin/ssh-keygen -q -t mldsa44-ed25519 -N '' -C '' -f "${dir}/host_hybrid" || die 'no hybrid host key'
    algos="${hybrid},${algos}"
    hostkeys="HostKey ${dir}/host_hybrid"$'\n'"${hostkeys}"
fi

{
    print -r -- "# Written by install-tailnet-sshd.zsh."
    print -r -- "Port ${port}"
    for a in $addrs ; do print -r -- "ListenAddress ${a}" ; done
    print -r -- "${hostkeys}
HostKeyAlgorithms ${algos}
PubkeyAcceptedAlgorithms ${algos}
AuthorizedKeysFile ${dir}/authorized_keys
AllowUsers $(id -un)
AuthenticationMethods publickey
PubkeyAuthentication yes
PasswordAuthentication no
KbdInteractiveAuthentication no
UsePAM no
PermitUserEnvironment no
X11Forwarding no
ClientAliveInterval 60
ClientAliveCountMax 5
AcceptEnv LANG LC_*
PidFile none
LogLevel VERBOSE
Subsystem sftp internal-sftp"
} > "$conf"
/usr/sbin/sshd -t -f "$conf" || die 'sshd rejects the settings.'

if [[ -x "$launcher" ]] ; then
    args="<string>${launcher}</string>"
else
    args="<string>/usr/sbin/sshd</string><string>-D</string>
		<string>-f</string><string>${conf}</string>
		<string>-E</string><string>${log}</string>"
fi

command cat > "$plist" <<P
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
	<key>Label</key><string>${label}</string>
	<key>ProgramArguments</key>
	<array>
		${args}
	</array>
	<key>RunAtLoad</key><true/>
	<!-- sshd exits when Tailscale has no address yet; try again. -->
	<key>KeepAlive</key><true/>
	<key>ThrottleInterval</key><integer>30</integer>
</dict>
</plist>
P
command chmod 644 "$plist"
command plutil -lint "$plist" >/dev/null || die 'bad plist'
launchctl bootout "${domain}/${label}" 2>/dev/null
for i in 1 2 3 4 5 ; do
    launchctl bootstrap "$domain" "$plist" 2>/dev/null && break
    (( i == 5 )) && die 'launchd did not take the job.'
    sleep 1
done
sleep 2
"${0:A}" --check
