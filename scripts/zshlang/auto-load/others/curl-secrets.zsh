##
#: Secrets on a command line are public on this machine: `ps` shows every
#: process's argv to every local user, and shell wrappers such as `reval-ec`
#: echo the whole command to stderr. So a token must never be a curl argument.
#:
#: These helpers hand header lines to curl through a process substitution,
#: `--header @<(print ...)`: zsh writes them into a pipe from its own memory
#: (`print` is a builtin, so nothing is exec'd with the secret), and curl's
#: argv holds only `@/dev/fd/N`. Stdin stays free for `--data @-`.
#:
#: See also `docs/api-keys.md` for the `~/.keys/<service>` header files, which
#: curl reads directly with `--header @<file>`.
##
function curl-secret-headers {
    : "usage: curl-secret-headers <header line>... -- <curl arg>...
Runs curl with the given header lines, which may hold secrets, passed through a pipe instead of argv."
    #: `curl_secret_headers_cmd' is the command to run instead of plain curl,
    #: e.g. `(curlm)'; it must pass its arguments on to curl.
    local -a curl_cmd=(command curl)
    if (( ${#curl_secret_headers_cmd} )) ; then
        curl_cmd=("${curl_secret_headers_cmd[@]}")
    fi

    local -a headers=()
    while (( $# )) && [[ "$1" != '--' ]] ; do
        headers+=("$1")
        shift
    done
    if [[ "$1" != '--' ]] ; then
        ecerr "$0: missing -- between the header lines and the curl arguments"
        return 2
    fi
    shift

    local h
    for h in "${headers[@]}" ; do
        #: One header per line is curl's file format, so a line break inside a
        #: value would smuggle in another header.
        if [[ -z "${h}" || "${h}" == *[$'\r\n']* ]] ; then
            ecerr "$0: a header line is empty or contains a line break"
            return 2
        fi
    done

    #: What `revaldbg' used to print at these call sites, minus the secrets.
    ecdbg "$(gquote "${curl_cmd[@]}" --header '@<secret headers>' "$@")"

    "${curl_cmd[@]}" --header @<(print -rl -- "${headers[@]}") "$@"
}

function curl-bearer {
    : "usage: curl-bearer <token> <curl arg>...
Runs curl with \`Authorization: Bearer <token>', the token passed through a pipe instead of argv."
    local token="${1}"
    if (( $# == 0 )) || [[ -z "${token}" ]] ; then
        ecerr "$0: empty token"
        return 2
    fi
    shift

    curl-secret-headers "Authorization: Bearer ${token}" -- "$@"
}
##
