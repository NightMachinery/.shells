##
function h-paste-from-remote-termux {
    : "usage: h-paste-from-remote-termux HOST
Print HOST's Termux clipboard to stdout over SSH."

    ensure-cmd ssh @RET

    if (( $# != 1 )) || [[ -z "$1" || "$1" == -* || "$1" == *[[:space:]]* ]] ; then
        ecerr "usage: h-paste-from-remote-termux HOST"
        return 2
    fi

    local host="$1"
    command ssh -n -T "$host" termux-clipboard-get
}

function tealy-paste {
    : "print the tealy Termux clipboard to stdout"

    h-paste-from-remote-termux tealy "$@"
}
##
function pbcopy-lilf {
    local inargs=''
    in-or-args2 "$@"
    local tmp
    tmp="$(gmktemp)" || ectrace @RET
    {
        ecn "${inargs[*]}" > $tmp @RET

        assert scp -C "$tmp" ${lilf_user}@${lilf_ip}:tmp/.remote_cp @RET
        # -C      Compression
    } always {
        silent trs-rm "$tmp"
    }
}

function pbpaste-lilf {
    assert scp -C ${lilf_user}@${lilf_ip}:tmp/.remote_cp ~/tmp/.remote_cp @RET

    pbpaste-remote
}

function pbpaste-remote {
    cat ~/tmp/.remote_cp @RET
}
aliasfn popr pbpaste-remote
##
function clipboard-socket-dir {
    : "usage: clipboard-socket-dir
Print the 0700 directory that holds the clipboard sockets, creating it if needed."
    #: listen.sock: where this machine's clipboard listener accepts text.
    #: remote.sock: where an ssh RemoteForward from the machine we came from
    #: puts that machine's listen.sock. See docs/clipboard-history.md.
    local dir="${NIGHT_SOCKETS_DIR:-${HOME}/.local/state}/clipboard"
    if [[ ! -d "${dir}" ]] ; then
        command mkdir -p -m 700 -- "${dir}" || return $?
    fi
    command chmod 700 "${dir}" || return $?
    print -r -- "${dir}"
}

function clipboard-remote-listen {
    : "usage: clipboard-remote-listen [<tcp-port>]
Write text received on our clipboard socket to the clipboard (MAGIC_COPY)."
    #: Without an argument it listens on the unix socket listen.sock, which
    #: only we can reach. A TCP port on 127.0.0.1 (the old default, 6070)
    #: takes text from any local process, and from web pages; it stays
    #: available as `clipboard-remote-listen 6070' for senders not yet moved.
    #: --verbose=1 keeps the received text out of the tmux scrollback.
    local port="${1}"

    if [[ -n "${port}" ]] ; then
        tmuxnew "clipboard-listen-${port}" \
            tcp_to_process -u --verbose=1 --bind=127.0.0.1 --port="${port}" MAGIC_COPY
    else
        local dir
        dir="$(clipboard-socket-dir)" @TRET
        tmuxnew "clipboard-listen-unix" \
            tcp_to_process -u --verbose=1 --unix="${dir}/listen.sock" MAGIC_COPY
    fi
        # tcp_to_process -u --bind=127.0.0.1 --port=${port} brishz_in=MAGIC_READ_STDIN brishzq.zsh h-clipboard-remote-listen
        # socat -d -d -u "TCP-LISTEN:${port},bind=127.0.0.1,fork" 'EXEC:env brishz_in=MAGIC_READ_STDIN brishzq.zsh h-clipboard-remote-listen'
    # 'EXEC:zsh -fc \"tee >(pbcopy)\"'
}

function h-clipboard-remote-listen {
    ensure-dir ~/logs/

    {
        # ecgray 'clipboard received input'

        local isColor_override=y

        local in
        # ecgray 'clipboard: loading stdin'
        in="${$(</dev/stdin ; print -n .)[1,-2]}"
        # ecgray 'clipboard: finished loading'

        {
            ec-sep-h
            ecn "$in"
            ec-sep-h
        } >&2

        if [[ "$in" =~ '^MAGIC_BELL_(bell\S?-?\S*)$' ]] ; then
            bell_name="${match[1]}"

            if isdefined "$bell_name" ; then #: @securityRisk9 @abundanceOfCaution
                reval "${bell_name}"
            fi
        else
            ecn "$in" |
                pbcopy
        fi
    } |& tee -a ~/logs/"clipboard_listen"
}
##
function h-clipboard-remote-socket {
    : "usage: h-clipboard-remote-socket
Print the forwarded clipboard socket, or fail if no ssh session forwards one."
    local sock="${NIGHT_SOCKETS_DIR:-${HOME}/.local/state}/clipboard/remote.sock"
    [[ -S "${sock}" ]] || return 1
    print -r -- "${sock}"
}

function pbcopy-remote {
    : "usage: ... | pbcopy-remote
Send stdin to the clipboard of the machine we came from over ssh."
    #: Through remote.sock, which an ssh RemoteForward provides (see
    #: docs/clipboard-history.md). copy_port=<port> sends to that TCP port on
    #: 127.0.0.1 instead, the old route. There is no automatic TCP fallback:
    #: once no ssh session forwards the port, any local user could listen
    #: there and collect what we send.
    #: Fails immediately and verbosely if nobody is listening:
    #: `echo test | copy_port=18023 pbcopy-remote`
    local port="${copy_port:-}"

    if [[ -n "${port}" ]] ; then
        socat - "tcp:127.0.0.1:${port}"
        return $?
    fi

    local sock
    sock="$(h-clipboard-remote-socket)" || {
        ecerr "$0: no forwarded clipboard socket (remote.sock); set copy_port=<port> for the TCP route"
        return 1
    }
    socat - "UNIX-CONNECT:${sock}"
}
alias pcr="pbcopy-remote"

function pbcopy-remote-from-local {
    #: Called on every recorded item (clipboard-add), so stay quiet and do
    #: nothing unless an ssh session forwards a clipboard socket here.
    h-clipboard-remote-socket > /dev/null || return 0
    pbpaste | pbcopy-remote
}

function bell-call-remote {
    local bell_name="${1}"
    local port="${bell_port:-}"

    if isLocal ; then
        reval "${bell_name}"
    else
        echo "MAGIC_BELL_${bell_name}" |
            copy_port="$port" pbcopy-remote
    fi
}
##
