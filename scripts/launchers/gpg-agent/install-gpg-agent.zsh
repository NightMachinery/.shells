#!/usr/bin/env zsh
# Install (or remove) the LaunchAgent that starts gpg-agent at login, from the
# desktop session. The cache is cleared on lock by [agfi:lock-security].
#
#   ./install-gpg-agent.zsh              # install / re-install (idempotent)
#   ./install-gpg-agent.zsh --uninstall  # leaves a running agent alone
#
# Run as your normal user, no sudo. Not directly in launchers/, whose
# executables run at every boot.
#
# gpg.conf deliberately has no `no-autostart': with it, signing fails outright
# whenever the agent is not running.

emulate -L zsh
set -o pipefail

label='com.user.gpg-agent'
src="${0:A:h}/${label}.plist"
dst="${HOME}/Library/LaunchAgents/${label}.plist"
domain="gui/$(id -u)"

(( EUID == 0 )) && { print -ru2 -- 'Run this as your normal user.' ; exit 1 }

launchctl bootout "${domain}/${label}" 2>/dev/null
case "${1:-}" in
    --uninstall) command rm -f -- "$dst" ;;
    '')
        command mkdir -p -- "${dst:h}" &&
            command cp -f -- "$src" "$dst" &&
            command plutil -lint -- "$dst" &&
            launchctl bootstrap "$domain" "$dst"
        ;;
    *) print -ru2 -- "unknown argument: ${1}" ; exit 1 ;;
esac
