##
#: The sudo dialogs: what asks for the password when sudo has no terminal
#: (agents, GUI-launched tools) and, through [agfi:night-sudo-touchid], for
#: plain `sudo' in local interactive shells.
#:
#: Three root-owned pieces in /usr/local/libexec:
#: - =night-askpass=, a copy of =configFiles/askpass/night-askpass.py=, the
#:   SUDO_ASKPASS that the shared Claude settings and the sudo alias name;
#: - =night-askpass-touchid=, built from =swift/night_askpass_touchid.swift=,
#:   which hands sudo the stored password after Touch ID;
#: - =pinentry-mac.app=, a copy of Homebrew's, the password dialog.
#:
#: They are copies, not links into this repository, because each one sees
#: the sudo password: anything running as the user could rewrite a
#: user-owned file into a password logger.
#:
#: See "Sudo dialogs" in =docs/macos-workstation.md=.
##
function night-sudo-dialogs-install {
    #: Install or update the sudo dialogs; one root step, skipped when every
    #: installed copy already matches its source.
    #:
    #: The Touch ID helper is always rebuilt in a temporary directory and
    #: compared byte for byte with the installed one. An ad-hoc signature has
    #: no timestamp, so an unchanged source builds to the same binary, the
    #: same code hash, and the keychain item keeps trusting it. A changed
    #: binary is a new code hash: re-run its =setup= afterwards.
    #:
    #: Usage: night-sudo-dialogs-install [--check]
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

    local night="${NIGHTDIR:-${HOME}/scripts}"
    local libexec=/usr/local/libexec
    local askpass_src="${night}/configFiles/askpass/night-askpass.py"
    local touchid_src="${night}/swift/night_askpass_touchid.swift"
    local pinentry_src=/opt/homebrew/opt/pinentry-mac/pinentry-mac.app
    local legacy="${libexec}/claude-askpass"

    if [[ ! -r "${askpass_src}" || ! -r "${touchid_src}" ]] ; then
        ecerr "$0: sources missing under ${night}"
        return 1
    fi
    if [[ ! -d "${pinentry_src}" ]] ; then
        ecerr "$0: ${pinentry_src} missing; brew install pinentry-mac"
        return 1
    fi

    local tmp
    tmp="$(command mktemp -d -t night-sudo-dialogs)" || return 1
    {
        local touchid_new="${tmp}/night-askpass-touchid"
        command swiftc -O -suppress-warnings "${touchid_src}" -o "${touchid_new}" || {
            ecerr "$0: swiftc failed" ; return 1 }
        command codesign --force --sign - --options runtime \
            --identifier night-askpass-touchid "${touchid_new}" || {
            ecerr "$0: codesign failed" ; return 1 }

        local -a stale=()
        command cmp -s "${askpass_src}" "${libexec}/night-askpass" || stale+=( night-askpass )
        command cmp -s "${touchid_new}" "${libexec}/night-askpass-touchid" || stale+=( night-askpass-touchid )
        command diff -rq "${pinentry_src}" "${libexec}/pinentry-mac.app" &>/dev/null || stale+=( pinentry-mac.app )
        [[ -e "${legacy}" || -L "${legacy}" ]] && stale+=( claude-askpass )
        local name
        for name in night-askpass night-askpass-touchid pinentry-mac.app ; do
            [[ -e "${libexec}/${name}" ]] || continue
            if [[ -L "${libexec}/${name}" ]] || command find "${libexec}/${name}" \
                \( ! -user root -o -perm -020 -o -perm -002 \) -print -quit | command grep -q . ; then
                (( ${stale[(Ie)${name}]} )) || stale+=( "${name}" )
            fi
        done

        if (( ${#stale} == 0 )) ; then
            ecgray "$0: all up to date"
        elif [[ -n "${check_p}" ]] ; then
            ecerr "$0: to install or fix: ${stale[*]}"
        else
            ecgray "$0: installing ${stale[*]} (one root step)"
            local -a sudo_cmd=( ${(@f)"$(h-sudo-cmd)"} )
            #: Absolute paths: root's environment is not ours to trust.
            "${sudo_cmd[@]}" /bin/sh -c '
set -eu
libexec=/usr/local/libexec
/bin/mkdir -p "${libexec}"
/usr/bin/install -o root -g wheel -m 755 "$1" "${libexec}/night-askpass"
/usr/bin/install -o root -g wheel -m 755 "$2" "${libexec}/night-askpass-touchid"
/bin/rm -rf "${libexec}/pinentry-mac.app.new"
/usr/bin/ditto "$3" "${libexec}/pinentry-mac.app.new"
/usr/sbin/chown -R root:wheel "${libexec}/pinentry-mac.app.new"
/bin/chmod -R go-w "${libexec}/pinentry-mac.app.new"
/bin/rm -rf "${libexec}/pinentry-mac.app"
/bin/mv "${libexec}/pinentry-mac.app.new" "${libexec}/pinentry-mac.app"
/bin/rm -f "${libexec}/claude-askpass"
' night-sudo-dialogs "${askpass_src}" "${touchid_new}" "${pinentry_src}" || {
                ecerr "$0: the root step failed" ; return 1 }
            if (( ${stale[(Ie)night-askpass-touchid]} )) ; then
                ecbold "Touch ID helper changed: run /usr/local/libexec/night-askpass-touchid setup (it asks for your login password once)"
            fi
        fi

        if [[ -x "${libexec}/night-askpass-touchid" ]] ; then
            local report
            report="$("${libexec}/night-askpass-touchid" check 2>&1)"
            ecgray "${report}"
            if [[ "${report}" == *'password stored: false'* ]] ; then
                ecbold "No stored password yet: run /usr/local/libexec/night-askpass-touchid setup"
            fi
        fi
        [[ -z "${check_p}" || ${#stale} == 0 ]]
    } always {
        command rm -rf -- "${tmp}"
    }
}
##
