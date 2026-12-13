function rexx(){
    xargs -d " " -n 1 -I _ "$=1" <<< "${@:2}"
}
function rex(){
    zargs -i _ -- "${@:2}" -- "$=1"
    #Using -n 1 fails somehow. Probably a zargs bug.
}
function rexa(){
    local i
    for i in "${@:2}"
    do
        eval "$(sed -e "s/_/${i:q:q}/g" <<< "$1")" #sed itself needs escaping, hence the double :q; I don't know if this works well.
    done
}
##
#: @duplicateCode/3866c2c635a34c482cded794696d7aed
function redo-eval {
    local fail_mode="${redo_fail_mode:-ignore}"
    local sleep_dur="${redo_sleep:-0}"

    local i=1
    local max="${@: -1}"

    while [[ "${max:u}" == "inf" || $i -le $max ]]
    do
        (( i++ ))

        eval "${@: 1:-1}" || {
            local retcode=$?

            if [[ "${fail_mode}" == ignore ]] ; then
                continue
            elif [[ "${fail_mode}" == exit ]] ; then
                return $retcode
            else
                ecerr "$0: Unknown fail mode: ${fail_mode}"
                return 1
            fi
        }

        if (( sleep_dur > 0 )) ; then
            reval-ecgray sleep "${sleep_dur}" || true
        fi
    done
}

function redo {
    redo-eval "$(gquote "${@: 1:-1}")" "${@: -1}"
}

function redo2 {
    redo "$@[2,-1]" "$1"
}

function redo-async {
    local cmd=( "$@[2,-1]" ) n="$1" i
    for i in {1..$n}; do
        reval "$cmd[@]" &
    done
}
##
function skipglob() {
    if test -n "${*[2,-1]}" ; then
        # ecdbg "$0: ${*[2,-1]}"
        eval "$1 $(gq "${@:2}")"
    fi
}
aliasfn skipemptyargs skipglob
aliasfn skipargs skipglob
function skipemptyin() {
    # whitespace doesn't matter in this application, and in fact needs to be ignored
    # local in="${$(</dev/stdin ; print -n .)[1,-2]}"
    local in="$(</dev/stdin)"
    test -z "$in" || { print -nr -- "$in" | reval "$@" }
}
aliasfn skipin skipemptyin
##
function indir {
    # we are not handling the autocompletion system at all
    local origfile="$1" dir="$(bottomdir "$1")" cmd=("${@:2}") cd_engine="${indir_cd_engine:-cdz}" origPWD=$PWD
    { test -e "$origfile" && test -d "$dir" } || {
        ##
        # ecerr "$0: '$origfile' is invalid (probably doesn't exist)"
        # return 1
        ##
        dir="$origfile" # using ffz
    }

    if test -z "$cmd[*]" ; then
        "${cd_engine[@]}" "$dir" || return $?
        return 0
    # elif [[ "$cmd[1]" == 'cd' ]] ; then
    #     "${cd_engine[@]}" "$dir" || return $?
    #     reval "${cmd[@]}"
    #     return $?
    fi

    "${cd_engine[@]}" "$dir" || return $?
    local dir_final=$PWD
    {
        reval-env "${cmd[@]}"
    } always {
        if [[ "$PWD" == "$dir_final" ]] ; then
            # if we are still in the directory that indir started in, go back to the original directory of the caller:
            cd "$origPWD"
        fi
    }
}
alias in=indir # best reserved for interactive use

function indir-mkdir {
    mkdir -p "$1" @TRET
    indir-exists "$@"
}
aliasfn indirm indir-mkdir

function indir-exists {
    @opts cd_engine cd @ indir "$@" # @todoing
}
##
typeset -ag exit_traps=( 0 INT TERM HUP EXIT ) # '0' alone seems enough though https://stackoverflow.com/questions/8122779/is-it-necessary-to-specify-traps-other-than-exit
alias trapexits='setopt localtraps ; trap "" $exit_traps[@]'
alias trapexits-release='trap - $exit_traps[@]'
function reval-notifexit {
    # always alone is not sufficient. Test with `zsh -c 'reval-notifexit iterm_focus.py'`.
    # But now always is most probably redundant.
    trapexits
    {
        ( reval "$@" ) # the subshell allows us to terminate this command via signals normally
    } always {
        brishz bell-sc2-eradicator_destroyed
        trapexits-release
        notif "$0: $@"
    }
}
##
function reval-env {
    test -z "$*" && return 0

    local clean_mode="$reval_env_clean" eval_engine=("${reval_env_e[@]:-eval}")
    local reval_env_clean='' reval_env_e=''
    # unsetting the input vars locally, so as to not change the defaults for inner calls to ourselves
    # example: `@opts e geval @ reval-env reval-env ec a`

    local env=()
    local i
    for i in "$@" ; do
        if [[ "$i" =~ '^([^=]*)=(.*)$' ]] ; then
            if bool $clean_mode ; then
                env+="$i"
            else
                env+="$(gq "$match[1]")=$(gq "$match[2]")"
            fi
            shift
        else
            break
        fi
    done

    local cmdhead="$1"
    local cmdbody=( "$@[2,-1]" )
    # var-show cmdhead cmdbody

    if bool $clean_mode ; then
        local cmdhead_path
        cmdhead_path="$(realpath2 "$cmdhead")" || {
            ecerr "reval-env: $cmdhead: not found"
            return 1
        }

        env -i "$env[@]" "${cmdhead_path}" "$cmdbody[@]"
    else
        local cmd
        if (( $# == 0 )) ; then
            cmd="$env[*]"
            #: `reval-env a=9` -> would actually set a=9 globally.

            #: Perhaps the below would be safer? But we'd need to special-case gquote-env if we do that.
            # cmd="$env[*] true"
        else
            cmd="$(gq "$cmdhead" "$cmdbody[@]")"
            if test -n "$env[*]" ; then
                cmd="$env[*] ${cmd}"
            fi
        fi

        "$eval_engine[@]" "$cmd"
    fi
    ## tests:
    # `reval-env sth=\"67 fin='"98" !!' echo-fin`
    ##
}

function gquote-env {
    reval_env_e=(ec) reval-env "$@"
}

function rgeval-env {
    reval_env_e=(geval) reval-env "$@"
}

function reval-env-ec {
    reval_env_e=(eval-ec) reval-env "$@"
}

function reval-ec-env {
    reval-env-ec "$@"
}

function env-clean() {
    @opts clean y @ reval-env "$@"
}
##
function sudo-group-p {
    #: Are we in a group that customarily grants sudo?
    #:
    #: This answers "am I a sudoer", which is NOT the same question as "can I
    #: get root right now without a password prompt" -- see [agfi:sudo-mode],
    #: which needs both.
    #:
    #: Deliberately not parsing the stderr of `sudo -n -v`: those strings are
    #: localized and differ between sudo versions, so a check built on them is
    #: silently wrong under a non-English locale. `id -nG` is neither. It also
    #: runs no `sudo` at all, so it cannot prompt.
    ##
    local groups=(${=$(command id -nG 2>/dev/null)})

    local g
    for g in ${groups[@]} ; do
        case "$g" in
            sudo|wheel|admin|root) return 0 ;;
        esac
    done

    return 1
}

typeset -g night_sudo_mode_cached=''

function sudo-mode {
    #: Prints exactly one of: root | nopass | password | none
    #:
    #: @warn Must never *prompt*. A password prompt on a headless host is a
    #: hang, not a question -- so `-n` throughout, never a bare `sudo`.
    #: @duplicateCode/1f9c2a6e [[NIGHTDIR:setup/bootstrap/profile.sh::night_sudo_detect]]
    #: shares this policy for the bootstrap, which runs before zshlang exists.
    #:
    #: Overrides, both read before the memo so they take effect in an already
    #: warm shell:
    #:   sudo_mode_force=<mode>  full manual override
    #:   NIGHT_SUDO=y|n          the same variable the bootstrap profile sets,
    #:                           so the two cannot disagree when it is explicit
    ##
    local forced="${sudo_mode_force}"
    if test -n "$forced" ; then
        case "$forced" in
            root|nopass|password|none) ec "$forced" ; return 0 ;;
            *)
                ecerr "$0: bad sudo_mode_force: $(gquote-sq "$forced")"
                return 1
                ;;
        esac
    fi

    case "${NIGHT_SUDO}" in
        y|yes|1|true|Y) ec nopass ; return 0 ;;
        n|no|0|false|N) ec none   ; return 0 ;;
    esac

    if test -n "$sudo_mode_recheck" ; then
        night_sudo_mode_cached=''
    fi
    if test -n "$night_sudo_mode_cached" ; then
        ec "$night_sudo_mode_cached"
        return 0
    fi

    local mode
    if (( EUID == 0 )) ; then
        #: Already root. sudo need not even be installed (containers).
        mode=root
    elif (( ! ${+commands[sudo]} )) ; then
        mode=none
    elif command sudo -n true < /dev/null &> /dev/null ; then
        #: The probe *is* the operation, so this needs no inference. It also
        #: catches a per-binary NOPASSWD: entry granted with no group at all --
        #: the shape [agfi:h-sudoers-no-pass] emits, invisible to the group check.
        mode=nopass
    elif sudo-group-p ; then
        #: A sudoer whose credential timestamp has expired. Distinguishing this
        #: from "not a sudoer" is the whole point: interactively it deserves a
        #: prompt, not a silent degrade to a user-local install.
        mode=password
    else
        #: Fail-safe direction. A wrong "none" costs us a fallback path; a
        #: wrong "yes" costs a hang on a host nobody is watching.
        mode=none
    fi

    night_sudo_mode_cached="$mode"
    ec "$mode"
}

function isSudoer {
    #: Can we reach root at all, password or not?
    local mode="$(sudo-mode)"

    [[ "$mode" == (root|nopass|password) ]]
}

function isSudoNopass {
    #: Can we reach root without anyone typing anything?
    local mode="$(sudo-mode)"

    [[ "$mode" == (root|nopass) ]]
}

function sudo-usable-p {
    #: May we get root *here*? Same as [agfi:isSudoer], except that a
    #: password-requiring sudo is useless where there is nobody to type it.
    #: This is the predicate callers should branch on.
    ##
    isSudoNopass || { isSudoer && isI }
}

function h-sudo-cmd {
    #: Prints the sudo argv appropriate *here*, one word per line, for
    #: `local sudo_cmd=( ${(@f)"$(h-sudo-cmd)"} )'.
    #:
    #: Plain sudo reads the password from /dev/tty, so with no controlling
    #: terminal it does not fail -- it HANGS until something times it out.
    #: Test for the tty itself rather than for an interactive shell: `zsh -ic'
    #: from an agent is interactive by every other measure and still has no
    #: tty. -A falls back to SUDO_ASKPASS there; -k so a warm timestamp cannot
    #: make a broken askpass setup look like it worked.
    #:
    #: This says *how* to invoke sudo, not *whether* to. Ask
    #: [agfi:sudo-usable-p] first where a refusal is recoverable.
    ##
    if { : < /dev/tty } 2>/dev/null ; then
        print -rl -- sudo
    else
        print -rl -- sudo -k -A
    fi
}
##
function sudo-patch-touchid-darwin {
    : "Enable Touch ID for sudo, including inside tmux, through /etc/pam.d/sudo_local."
    #: sudo_local (macOS 14+) is included by /etc/pam.d/sudo and survives OS
    #: updates, which reset /etc/pam.d/sudo itself. pam_reattach
    #: (https://github.com/fabianishere/pam_reattach) lets pam_tid reach the GUI
    #: session from tmux; `ignore_ssh` skips it over SSH, where Touch ID cannot work.
    #:
    #: @warn A PAM line naming a missing module can break sudo entirely, and a
    #: broken PAM file is hard to repair without sudo
    #: (https://superuser.com/questions/1368246). That is what happened when an
    #: older version of this function sed-edited /etc/pam.d/sudo; BSD sed also
    #: inserted a literal `n` for `\n`. So the module is installed and checked
    #: first, and the file is written whole. Keep this sudo session open until
    #: `sudo -k ; sudo -v` works in another terminal.
    ##
    if ! isDarwin ; then
        ecerr "$0: macOS only"
        return 1
    fi

    local pam_d=/etc/pam.d
    if command grep -q '^auth[[:space:]].*pam_tid\.so' "${pam_d}/sudo" ; then
        ec "$0: ${pam_d}/sudo already enables pam_tid (set up by hand or by an older version); leaving it alone"
        return 0
    fi
    if ! command grep -q '^auth[[:space:]]*include[[:space:]]*sudo_local' "${pam_d}/sudo" ; then
        ecerr "$0: ${pam_d}/sudo does not include sudo_local (macOS older than 14?); add the lines to it by hand"
        return 1
    fi

    if ! brew list --formula pam-reattach &>/dev/null ; then
        reval-ec brew install pam-reattach @RET
    fi
    local reattach
    reattach="$(brew --prefix)/lib/pam/pam_reattach.so" @TRET
    if ! test -e "${reattach}" ; then
        ecerr "$0: pam_reattach is not at ${reattach}; refusing to reference a missing module"
        return 1
    fi

    local content="auth       optional       ${reattach} ignore_ssh
auth       sufficient     pam_tid.so
"
    local dest="${pam_d}/sudo_local"
    if test -e "${dest}" ; then
        if [[ "$(<"${dest}")"$'\n' == "${content}" ]] ; then
            ec "$0: ${dest} is already set up"
            return 0
        fi
        ecerr "$0: ${dest} exists with other content; merge these lines into it by hand, pam_reattach first:"
        ecerr "${content}"
        return 1
    fi

    local sudo_cmd=( ${(@f)"$(h-sudo-cmd)"} )
    local tmp
    tmp="$(command mktemp)" @TRET
    {
        print -rn -- "${content}" > "${tmp}" @RET
        #: /usr/bin/install, not `install': sudo runs a binary, and the shell's
        #: own `install' may be something else entirely.
        reval-ec "${sudo_cmd[@]}" /usr/bin/install -m 444 -o root -g wheel "${tmp}" "${dest}" @RET
    } always {
        command rm -f -- "${tmp}"
    }
    command cat -- "${dest}"
    ecgray "$0: test it with \`sudo -k ; sudo -v\` in ANOTHER terminal before closing this one."
}

# function sudo() {
#     unset -f sudo
#     sudo-patch-touchid-darwin
#     command sudo "$@"
# }
##
function h-sudoers-no-pass {
    #: You need to add the output of this function to the sudoers file manually using =visudo=.
    ##
    local binary="${1}"
    assert-args binary @RET

    if [[ ! -f "$binary" ]]; then
        # binary="${commands[$binary]}"
        #: Since we are storing the hash of the binary, using the real path is better than a possible symlink. The symlink breaks if it points to an updated binary anyway.
        binary="$(realpath2 "${binary}")" @TRET
    fi

    if [[ ! -f "$binary" ]]; then
        ecerr "Error: File does not exist: $binary"
        return 1
    fi

    local hash
    hash="$(openssl dgst -binary -sha256 "${binary}" | openssl base64)" @TRET
    # hash="$(sha256sum "$binary" | awk '{print $1}')" @TRET

    if [[ -z "$hash" ]]; then
        ecerr "Error: Unable to compute hash for the binary at: $binary"
        return 1
    fi

    local user
    user="$(whoami)" @TRET

    ec "${user} ALL=(ALL) NOPASSWD: sha256:${hash} ${binary}"
}

function sudoers-no-pass {
    local i
    for i in $@ ; do
        h-sudoers-no-pass "$i"
        ec
    done  |
        cat-copy-if-tty
}
##
function sudo-with-alias {
    ##
    #: @deprecated? This seems a bit dangerous, perhaps it's best not to use it.
    #:
    #: * @tests
    #: `alias bb='bash -c' && sud fin='h j a' bb 'echo $fin'`
    ##
    local env=()
    local i
    for i in "$@"
    do
        if [[ "$i" =~ '^([^=]*)=(.*)$' ]]
        then
            env+="$i"
            shift
        else
            break
        fi
    done

    local cmdhead="$1"
    cmdhead=($(expand-alias-strip "$cmdhead"))

    local cmdbody=("$@[2,-1]")

    local cmd_binary
    { cmd_binary="$(realpath2 "${cmdhead[1]}")" && test -n "$cmd_binary" } || {
        local ret=$?
        ecerr "$0: realpath2 could not find '${cmdhead[1]}'"
        return $ret
    }

    revaldbg sudo "$env[@]" "$cmd_binary" "${(@)cmdhead[2,-1]}" "$cmdbody[@]"
}
##
function sudoify {
    local head="$1" ; shift

    fnswap "$head" "sudo $head" "$@"
    #: @tip command is also a unix command, and so can be sudoified
}
##
function envless {
    local cmd=("$@")
    cmd[1]="${commands[$cmd[1]]}"

    ensure-array envless_engine
    local engine=("${envless_engine[@]}")
    if test -z "${engine[*]}"; then
        engine=(reval-ecgray env -i)
    fi

    local opts=()

    ensure-array envless_vars
    local vars=(
        HOME

        KITTY_WINDOW_ID

        TERM_PROGRAM
        TERMINFO
        TERM

        SSH_CLIENT

        #: Where this shell *is*, not how it is configured -- the same reason
        #: TERM and SSH_CLIENT are on this list. Dropping these does not give
        #: you a clean shell, it gives you a shell sitting in a tmux pane that
        #: does not know it: `isTmux' says no and
        #: [agfi:tmux-session-rename-current] refuses to run. The loss is
        #: permanent, too, because `zsh-restart' execs over the pane's own root
        #: process, so every later process in that pane inherits the hole --
        #: including an agent launched there hours afterwards.
        #: [agfi:h-tmux-env-repair] is the cure for a pane already in that
        #: state; this is the cure for making more of them.
        TMUX
        TMUX_PANE

        "${envless_vars[@]}"
    )

    for var in "${vars[@]}" ; do
        if test -n "${(P)var}" ; then
            opts+=("${var}=${(P)var}")
        fi
    done

    "${engine[@]}" "${opts[@]}" "${cmd[@]}"
}

unalias zsh-restart 2>/dev/null
function zsh-restart {
    #: `nohistory' only unsets HISTFILE, which `env -i' would lose: startup
    #: sets it again. ZSH_NOHISTORY tells the new shell to unset it, too
    #: (see personal/config.zsh).
    local nohistory=''
    if [[ -z "${HISTFILE}" ]] ; then
        nohistory=y
    fi

    ZSH_PWD="$PWD" ZSH_NOHISTORY="${nohistory}" envless_engine=(exec env -i) envless_vars=(ZSH_PWD ZSH_NOHISTORY) envless zsh
}
alias sbb='zsh-restart'
alias sss='zsh-restart'
##
##
function shebang-bypass {
    : "usage: shebang-bypass <command-or-path> [<arg> ...]
Run a #! script through its interpreter, so the kernel never handles its #! line."
    #: A stopgap for a kernel leak until macOS 27; see docs/macos-shebang-leak.md before
    #: using it anywhere new.
    #:
    #: The words after the interpreter are split on whitespace, as the macOS kernel does
    #: (Linux would pass them as one argument). A file without a #! line runs as is.
    local cmd="${1}"
    assert-args cmd @RET
    shift

    local file="${cmd}"
    if [[ "${cmd}" != */* ]] ; then
        file="$(whence -p -- "${cmd}")" || {
            ecerr "$0: command not found: ${cmd}"
            return 127
        }
    fi

    #: The two bytes first, so a binary is not read up to its first newline (25K into
    #: kitty's, a byte at a time). A file we cannot read (mode 111 still runs) has no
    #: #! line we could use, and testing first keeps zsh's "permission denied" away.
    local magic='' line=''
    if [[ -r "${file}" ]] ; then
        {
            read -r -u 0 -k 2 magic && [[ "${magic}" == '#!' ]] && read -r -u 0 line
        } < "${file}" || true
    fi

    #: Split on blanks, as the kernel does, whatever IFS the caller set.
    local IFS=$' \t'
    local interpreter=( ${=line} )
    if [[ "${magic}" == '#!' ]] && (( ${#interpreter} )) ; then
        "${interpreter[@]}" "${file}" "$@"
    else
        "${file}" "$@"
    fi
}

function shebang-bypass-def {
    : "usage: shebang-bypass-def <command> ...
Define, for each command, a function of the same name that runs it with shebang-bypass."
    #: So every zsh caller goes through it with no change at the call site; see
    #: docs/macos-shebang-leak.md. A name that is already an alias or function is left alone.
    local cmd
    for cmd in "$@" ; do
        if (( ${+functions[$cmd]} || ${+aliases[$cmd]} )) ; then
            continue
        fi
        functions[$cmd]="shebang-bypass ${(q)cmd} \"\$@\""
    done
}
#: Measured hot paths only; see docs/macos-shebang-leak.md.
shebang-bypass-def paste_files.swift brew sponge kitty vcsh rtl_reshaper.dash screen_color_filter.py
