##
function chronic-all {
    tmuxzombie-kill
    rm-caches
    chronic-backup
    chronic-update
    chronic-anticreep
    chronic-certs

    cleanup
}

function chronic-certs {
    if test -d ~/.znc ; then
        assert cat $HOME/.local/share/caddy/certificates/acme-v02.api.letsencrypt.org-directory/irc*.lilf.ir/*.(key|crt) > ~/.znc/znc.pem @RET
    fi
}

function chronic-update {
    : "usage: chronic-update
Update codex, uv tools, pip packages, yt-dlp, tldr and brew, at most weekly."
    #: chronic-all runs at every login (and Kitty start), but this part
    #: fetches and runs code from the network, so it runs at most once per
    #: chronic_update_interval seconds (a week), and the Python updates take
    #: only releases at least chronic_update_cooldown_days (7) days old; see
    #: docs/install-cooldown.md. `deus chronic-update' skips both.
    local cooldown_days="${chronic_update_cooldown_days:-7}"
    local interval="${chronic_update_interval:-$(( 7 * 86400 ))}"
    local stamp_file="${chronic_update_stamp_file:-${HOME}/.local/state/chronic-update.last}"

    zmodload zsh/datetime
    if ! isDeus && [[ -r "${stamp_file}" ]] ; then
        local last="$(<"${stamp_file}")"
        if [[ "${last}" =~ '^[0-9]+$' ]] && (( EPOCHSECONDS - last < interval )) ; then
            ecgray "$0: skipped; last ran $(( (EPOCHSECONDS - last) / 3600 ))h ago (deus to force)"
            return 0
        fi
    fi

    local cutoff span
    cutoff="$(install-cooldown-cutoff "${cooldown_days}")" @RET
    span="$(install-cooldown-cutoff --span "${cooldown_days}")" @RET
    if [[ -z "${span}" ]] ; then
        #: deus: the latest. uv stores the cooldown in each tool's receipt and
        #: reuses it, so lift it explicitly rather than leave it unset.
        span="$(deusvult='' install-cooldown-cutoff 0)" @RET
    fi
    local uv_pip_opts=()
    if [[ -n "${cutoff}" ]] && isdefined-cmd uv ; then
        #: pip-install goes through `uv pip'; plain pip has no such option.
        uv_pip_opts=(--exclude-newer "${cutoff}")
    fi

    codex-install

    #: CLI tools (fanficfare, pytube, spotdl, ...) are uv tools; see
    #: [[NIGHTDIR:docs/python-envs.md]]. Libraries stay in the conda env.
    UV_EXCLUDE_NEWER="${span}" uv-tools-upgrade
    #: Pinned, so this step never installs a release nobody chose. These are
    #: the versions mb2 had on 2026-12-06. To bump one, check its changelog,
    #: run `pi <pkg>==<version>', test, and edit the pin here.
    local pip_pins=( tzdata==2026.6 ytmusicapi==1.12.4 spotipy==2.26.0 )
    pip-install "${uv_pip_opts[@]}" "${pip_pins[@]}"

    #: yt-dlp-update with the cooldown. The `youtube-dl' function's per-use
    #: update (youtube_dl_autoupdate_p) goes through the same cooldown.
    reval-ecgray pip-install "${uv_pip_opts[@]}" "yt-dlp[default,curl-cffi]"

    # $proxyenv yt-dlp --update-to nightly

    tldr --update

    ##
    #: brew has no release cooldown.
    brew update

    if isServer ; then
        brew upgrade
        brew cleanup
    fi

    if isLocal ; then
        # re 'brew upgrade' sth # triggers upgrading everything, which we can't afford on weak servers

        # brew upgrade microsoft-edge @STRUE #: needs @sudo
    fi
    ##

    ( umask 077 && print -r -- "${EPOCHSECONDS}" >| "${stamp_file}.tmp.$$" &&
        command mv -f "${stamp_file}.tmp.$$" "${stamp_file}" ) ||
        ecerr "$0: could not record the run in ${stamp_file}"
}

function chronic-backup {
    if isLilf ; then
        backup-private-common
    fi

    re backup-file $timetracker_db $HISTFILE
    backup-cron

    if isLocal && isMe ; then
        backup-arc

        backup-startupSh

        # ziib-all

        # backup-rsync
    fi
}

function chronic-anticreep {
    ansifold-path-fix @STRUE
    ##
    pip uninstall -y enum34 # Since python 3.6 the enum34 library is no longer compatible with the standard library.
    pip uninstall -y typing # same
    pip uninstall -y dataclasses # same
    #: No longer forced: `urllib3<2` (for the dead cfscrape) would downgrade the
    #: env below what current libraries need, and removing pyOpenSSL protected
    #: a BrishGarden that now has its own uv tool venv.
}
##
function cron-commands-reboot-get {
    crontab -l |
        perl -nle 'print $1 if /^\s*\@reboot\s+(.+)/'
}

function cron-commands-reboot-run {
    local cmds
    cmds=(${(@f)"$(cron-commands-reboot-get)"})

    for cmd in $cmds[@] ; do
        eval-ec "$cmd"
    done
}
##
