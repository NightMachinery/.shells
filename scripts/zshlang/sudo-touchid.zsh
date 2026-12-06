##
#: Plain `sudo' through the Touch ID askpass, in interactive shells on a Mac
#: that has it installed.
#:
#: `.zshenv' sources this file in interactive shells only, and aliases `sudo'
#: to [agfi:night-sudo-touchid] when [agfi:h-night-sudo-touchid-usable-p]
#: holds at shell start. The askpass then asks for Touch ID with the command
#: shown, and falls back to the password dialog. Everywhere else
#: (non-interactive shells such as agents' and BrishGarden's, SSH sessions,
#: Linux, a Mac without the helper) `sudo' stays /usr/bin/sudo with its
#: terminal prompt. See `swift/claude_askpass_touchid.swift'.
#:
#: Paths are literals, not variables, so nothing in the environment can point
#: `sudo' at another program.
##
function h-night-sudo-touchid-usable-p {
    : "Whether plain sudo should go through the Touch ID askpass in this shell."
    [[ -o interactive ]] || return 1
    [[ "${OSTYPE}" == darwin* ]] || return 1
    #: Touch ID cannot show over SSH; the terminal prompt works there.
    [[ -z "${SSH_CONNECTION}${SSH_CLIENT}${SSH_TTY}" ]] || return 1
    [[ -x /usr/bin/sudo && -x /usr/local/libexec/claude-askpass-touchid && -x /usr/local/libexec/claude-askpass ]]
}

function night-sudo-touchid {
    : "usage: like sudo; adds -A with the Touch ID askpass unless the call already says how to read the password."
    setopt localoptions extendedglob

    #: Calls where -A does not belong go to sudo untouched: no arguments, the
    #: options that must stand alone, and any word that looks like -S/--stdin
    #: or -A/--askpass. That last test also catches a command's own flags
    #: (`sudo pacman -Syu'); those just keep the terminal prompt.
    if (( $# == 0 )) || [[ "${1}" == (-K|--remove-timestamp|-V|--version|-h|--help) ]] \
        || [[ "$*" == (-k|--reset-timestamp) ]] ; then
        /usr/bin/sudo "$@"
        return $?
    fi
    local arg
    for arg in "$@" ; do
        if [[ "${arg}" == (--stdin|--askpass|-[[:alnum:]]#[SA][[:alnum:]]#) ]] ; then
            SUDO_ASKPASS="${SUDO_ASKPASS:-/usr/local/libexec/claude-askpass}" /usr/bin/sudo "$@"
            return $?
        fi
    done

    SUDO_ASKPASS=/usr/local/libexec/claude-askpass /usr/bin/sudo -A "$@"
}
##
