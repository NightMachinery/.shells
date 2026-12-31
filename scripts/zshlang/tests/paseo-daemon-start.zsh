#!/usr/bin/env zsh
# Hermetic regression tests for paseo-start and paseo-restart: the daemon must
# be stopped and started by the CLI that ~/.ypaseo/daemon-activate.zsh links,
# also when an older paseo comes first on PATH (as in a launchd job's shell).
# No real daemon, home directory or config is touched.
# Run with: zsh -f this-file

setopt errexit nounset pipefail

typeset -gr root="${0:A:h:h:h}"
typeset -g tmp
tmp="$(command mktemp -d "${TMPDIR:-/tmp}/paseo-daemon-start.XXXXXX")"
function cleanup {
    [[ -n "${tmp:-}" && "${tmp:t}" == paseo-daemon-start.* ]] && command rm -rf -- "${tmp}"
}
trap cleanup EXIT

function fail { print -ru2 -- "FAIL: $*"; exit 1; }
function check { [[ "$2" == "$3" ]] || fail "$1: expected '$3', got '$2'"; print -r -- "ok: $1"; }

#: What paseo.zsh needs from the shared basics.
function ecerr { print -ru2 -- "$@"; }
function isDarwin { return 1; }
alias -g '@RET'='|| return $?'
setopt aliases
source "${root}/zshlang/auto-load/others/paseo.zsh"

typeset -gx HOME="${tmp}/home" CALLS="${tmp}/calls" SHELL=/bin/sh
unset YPASEO_DAEMON_HOME PASEO_HOME
typeset -g store="${HOME}/.local/share/ypaseo-daemon"

#: Like the real ones: a CLI rejects a config with a key it does not know.
function fake-cli {
    local file="$1" name="$2" knows="$3"
    command mkdir -p -- "${file:h}"
    print -rl -- '#!/bin/sh' \
        "echo \"${name} \$*\" >> \"\$CALLS\"" \
        "if [ \"\$2\" = start ] && [ ${knows} = n ] && grep -q defaultSendBehavior \"\$HOME/.paseo/config.json\"; then" \
        '  echo "Unrecognized key: defaultSendBehavior" >&2; exit 1; fi' >| "${file}"
    command chmod +x "${file}"
}
command mkdir -p -- "${HOME}/.paseo" "${HOME}/.ypaseo" "${HOME}/bin"
print -r -- '{"agents":{"defaultSendBehavior":"steer"}}' >| "${HOME}/.paseo/config.json"
typeset -g config_before="$(<"${HOME}/.paseo/config.json")"
fake-cli "${tmp}/pnpm/paseo" pnpm-old n
fake-cli "${store}/releases/r1/node_modules/.bin/paseo" r1 y
fake-cli "${store}/releases/r2/node_modules/.bin/paseo" r2 y
command ln -s releases/r1 "${store}/active"
command ln -s "${store}/active/node_modules/.bin/paseo" "${HOME}/bin/paseo"
#: Stands in for the real activation: switches to r2 while the daemon is down.
print -rl -- '#!/bin/sh' "ln -sfn releases/r2 '${store}/active'" >| "${HOME}/.ypaseo/daemon-activate.zsh"
command chmod +x "${HOME}/.ypaseo/daemon-activate.zsh"

path=("${tmp}/pnpm" "${HOME}/bin" /usr/bin /bin)
rehash
check 'the old CLI is first on PATH' "$(whence -p paseo)" "${tmp}/pnpm/paseo"

paseo-restart || fail 'paseo-restart failed with an old paseo first on PATH'
check 'the old build stops, the activated one starts' "$(<"${CALLS}")" $'r1 daemon stop\nr2 daemon start'
check 'the config is untouched' "$(<"${HOME}/.paseo/config.json")" "${config_before}"

: >| "${CALLS}"
paseo-start --port 1
check 'options reach daemon start' "$(<"${CALLS}")" 'r2 daemon start --port 1'

#: ~/.local/bin is where the link lives on hosts that list it first.
command mv -- "${HOME}/bin/paseo" "${tmp}/link"
command mkdir -p -- "${HOME}/.local/bin"
command mv -- "${tmp}/link" "${HOME}/.local/bin/paseo"
check 'a link in ~/.local/bin is used' "$(h-paseo-bin)" "${HOME}/.local/bin/paseo"

#: `daemon-activate.zsh --off' removes the link: back to PATH.
command rm -f -- "${HOME}/.local/bin/paseo"
check 'without the link, PATH decides' "$(h-paseo-bin)" "${tmp}/pnpm/paseo"
print -r -- '#!/bin/sh' >| "${HOME}/bin/paseo"
command chmod +x "${HOME}/bin/paseo"
check 'a file that is not our link is not preferred' "$(h-paseo-bin)" "${tmp}/pnpm/paseo"

path=(/usr/bin /bin)
rehash
if paseo-start 2>/dev/null ; then fail 'paseo-start succeeded without a paseo' ; fi
print -r -- 'ok: a missing paseo is an error'
print -r -- 'paseo-daemon-start: all passed'
