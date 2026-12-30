## Vars
export mpv_audio_ipc=~/tmp/.mpv_audio_ipc
## Functions
function hear-noipc {
    local vol="${hear_volume:-${hear_v:-70}}"

    bella_zsh_disable1

    command-mpv --script-opts-add=autotag-enabled=no --script=$MPV_HOME/scripts/load_renamer.lua --volume="$vol" --keep-open=no --no-video $MPV_AUDIO_NORM "$@"
}
@opts-setprefix hear-noipc hear
##
# aplay (linux only)
# paplay (PulseAudio)
# afplay (macOS only), fast
# mplayer -quiet
# aliasfn hearinvisible silent ffplay -autoexit -nodisp -loglevel panic # faster startup than mpv
function hearinvisible() {
    if (( ${#@} == 0 )) ; then
        return 1
    fi

    hearinvisible-playfast --norm "$@"
}
@opts-setprefix hearinvisible hear
function hearinvisible-fast() {
    hearinvisible-playfast "$@"
    # For even faster startup, disable `--norm`. That option processes the whole input once before playing, which takes a second or two for minute-long files
}
@opts-setprefix hearinvisible-fast hear

function hear-sox {
    : "usage: hear-sox <gain-db> [<sox-option> ...] <file> ...
Applies the sox options and gain, then plays the result once."

    local gain="$1"
    assert-args gain @RET ; shift

    if ! isDarwin ; then
        command play "$@" -G gain "$gain"
        return $?
    fi

    #: Never let sox open the speakers on macOS. Its coreaudio driver calls
    #: AudioDeviceStart while holding the lock its own audio callback needs, so
    #: `play' occasionally deadlocks at startup and never exits. CoreAudio keeps
    #: waiting for that dead client, which makes the audio of EVERY app stutter
    #: and repeat until the process is killed. sox_ng has the same bug.
    #: So sox only renders here, and afplay does the playing.
    local rendered retcode=0
    rendered="$(gmktemp --suffix=.wav)" @RET
    {
        command sox -G "$@" "$rendered" gain "$gain" && command afplay "$rendered" || retcode=$?
    } always {
        command rm -f -- "$rendered"
    }
    return $retcode
}

function hearinvisible-playfast {
    local vol="${hear_volume:-${hear_v:-1}}" loudidle="${hear_loudidle}"
    if volume-mute-p || headphones-p || quiet-public-audio-p ; then
      loudidle=n
    fi

    bella_zsh_disable1

    if (( ${#@} == 0 )) ; then
        return 1
    fi

    if (( vol >= 10 )) ; then
        ecgray "$0: Volume assumed to be in the 100 scale"
        vol=$(( vol / 100.0 )) @TRET
    fi

    if bool $loudidle ; then
        if (( $(idle-get) >= 20 )) && (( $(volume-get) >= 20 )) && ! sharif-vc-p ; then
            loudidle=y
            trapexits
        else
            loudidle=''
        fi
    fi

    local vol_orig
    {
    if bool $loudidle ; then
        vol_orig="$(volume-get)"
        volume-set 100
    fi
    (
        local file="${@[-1]}" # @hack
        local ext="${file:e}"
        if [[ "$ext" = m4a ]] ; then
            #: sox does not support m4a (with our compile options at least)
            arr0 "$@" | filter0 test -e | inargs0 assert-dbg silent hear
        else
            assert-dbg silent hear-sox "$vol" "$@"
        fi
    )
    } always {
        if bool $loudidle ; then
            if [[ "$vol_orig" != 100 ]] ; then
                # we need this condition or concurrent calls to us can cause race conditions that will reset the volume to 100
                volume-set "$vol_orig"
            fi
            trapexits-release
        fi
    }
    ## tests:
    # `bell_awaysh=no fnrep idle-get 'ec 300' bell-lm-mhm`
    ##
}
@opts-setprefix hearinvisible-playfast hear
aliasfn heari hearinvisible
@opts-setprefix heari hear
aliasfn hearinvisible-mpv silent hear-noipc --no-terminal --load-scripts=no
@opts-setprefix hearinvisible-mpv hear
##
aliasfn hear hear-noipc
function hear-ipc {
    # arger "${(0@)$(rpargs "$@")}"
    comment '(0@) inserts empty elements with quoting'
    hear-noipc --input-ipc-server="${mpv_audio_ipc}" ${(0@)"$(rpargs "$@")"} #--no-config  #'ffplay -autoexit -nodisp -loglevel panic'
}

function hear-rnd() {
    hearinvisible "$(rndarr "$@")"
}
@opts-setprefix hear-rnd hear # @inuse
##
function songc {
    # Please note that I am relying on the auto-load plugin of mpv to load all files in a folder. If you don't have that, remove the `-e EXT` filters of fd in this function.

    bella_zsh_disable1

    local p="${@: -1}"
    if test -z "${p##-*}" ; then
        set -- $@ '.' #Don't quote or you'll get ''s.
        p='.'
    fi
    local f2="$(playlister "$p")"
    local f=( ${(@f)f2} )

    playlist-auto-create "${f[@]}"

    ! test -z "$f[*]" && { touch-tracks  "${(@f)f}" ; hear-ipc "${@:1:-1}" "${(@f)f}" }
}

function touch-tracks {
    comment "songd dir-touches using touch-tracks, but songc does not. We can of course add an env var and dir-touch here ... Using 'mus' (so songd) might also work ..."

    if bool "${touch_tracks_recursive:-n}" ; then
        local f tt i
        tt=()
        typeset -U tt
        f=( "$@" )
        for i in "$f[@]"
        do
            tt+=( "$(bottomdir "$i")"/*(DN) )
        done
        touch-tracks_ "$tt[@]"
    else
        touch-tracks_ "$@"
    fi
}

touch-tracks_() {
    local track
    for track in "$@"
    do
        # debugcol=(200 10 255) ecdbg "Touching $track"
        test -e "$track" && serr touch "$track" #"$(bottomdir "$track")"
    done
}

function playlistc {
    : "fuzzy choose between existing playlists"

    bella_zsh_disable1

    local hear_playlist_shuffle="${hear_playlist_shuffle:-y}"
    local query
    query=".m3u$ !/old/ $(fz-createquery "$@")"

    local playlists
    playlists=("${(@f)$(fd --exclude .git --follow -t f '.' "${playlist_dir}" | fz -q "${query}")}") @RET

    ec "Playing playlist(s) $playlists"
    hear-playlist "${(@)playlists}"
}

function playlister() {
    : "outputs a list of files (a playlist) on stdout"

    bella_zsh_disable1

    local fz_q=''
    local first=y
    for ext in ${audio_formats[@]} ${video_formats[@]} ; do
        if test -z "$first"; then
            fz_q+="| "
        fi
        fz_q+="'.$ext "
        first=''
    done
    fz_q+=' !workout ' # @personal

    # @warn fzp can cause a broken pipe in non-interactive mode
    find-music "$@" | fzp --history "$music_dir/.fzfhist" "$fz_q" | sponge
    # @workaround By adding the extensions to the query, we force it to show paths from the end.
    # --keep-right: Keep the right end of the line visible when it's too long. Effective only when the query string is empty.
}

function find-music {
    bella_zsh_disable1

    local fd_pat='.'
    local opts=()

    for ext in $media_formats[@] ; do
        opts+=(-e "$ext")
    done

    memoi_expire="${fm_expire:-0}" memoi_skiperr=y memoi-eval fd -c never --follow "$opts[@]" --full-path "$fd_pat" "${music_dir:-$HOME/my-music}" |
        gsort |
        sponge |
        ugbool "$*"
    # Do NOT use --absolute-path, as we want relative-path playlists
}

function songd {
    # music_dir=~/my-music/ ; musiccache='' # Update: Bug solved in newer versions (fine on 5.8). See https://www.zsh.org/mla/workers/2019/msg00700.html # To hardcode-circumvent zsh's unset bug.
    doc 'Use songc to play already downloaded files.
    Set PRUNE_SONGD_DAYS to, e.g., +120 to remove files older (measured by access time) than 120 days from the cache.'
    comment songd expects existent query

    # ecdbg "${0} called with: " "$@"

    bella_zsh_disable1

    [[ "${@: -1}" =~ '--?.*' ]] && set -- "$@" ''
    local music_dir="${music_dir}/${musiccache:-cache}"
    local musiccache='/' #To avoid recursion. Can't be empty or it'll auto replace.
    mkdir -p "$music_dir"
    test -z "$PRUNE_SONGD_DAYS" || {
        gfind "$music_dir" -mindepth 1 -type f -mtime "$PRUNE_SONGD_DAYS" -print -delete >> "$logdir"/prune_songd 2>&1 | tee
        # Access time itself is hard to use
        # https://unix.stackexchange.com/questions/530896/removing-directories-not-accessed-in-x-days
        # So we TOUCH :')
    }
    silence eval '\rm -r -- "$music_dir/"*(-@D)' #The characters in parentheses are glob qualifiers: - to dereference symlinks, @ to match only symlinks (the combination -@ means broken symlinks only), and D to match dot files. To recurse into subdirectories, make that rm -- **/*(-@D).
    local bp
    { test "${1}" = "-d" || test "$1" = "-a" || test "$1" = "-p" } && {
        bp="$1"
        shift
    }
    ecdbg "$@"
    local q="${@: -1}"
    local spath="$music_dir/${q:gs#/# }/"
    ecdbg "spath: $spath"
    ecdbg "real spath:"  "$(grealpath -- "$spath")"
    test "$bp" = "-d" && {
        trs "$(grealpath -- "$spath")"
        trs "$spath"
        true
    } || {
        { test -n "$q" && test -e "$spath" } && {
            ecdbg Cache found
            touch "$(bottomdir "$spath")"
            eval 'touch-tracks "$spath"/*' || {
                ecdbg Could not TOUCH tracks, probably no tracks are available.
                trs "$spath"
                false
            } && {
                hear-ipc "${@:1:-1}" "$spath"
                true
            }
        } || {
            local usedCache=''
            [[ "$q" =~ "^http" ]] || {
                # colorbg 0 0 255
                # colorfg 0 255 0
                # find-music "$q" #Printing available music
                comment 'the -1 autoselect feature of fzf can cause false positives but you can then just interrupt mpv which will make it exit non-zero.'
                comment "songc currently feeds the query into fd, so it's not fuzzy."
                # ecdbg "Calling songc with: "
                # re 'ecdbg "arg: "' "$@"
                # ecdbg "music_dir: $music_dir"
                music_dir="${music_dir:h}" songc "$@" && { usedCache='y' && return 0 } || ecdbg "songc exited $?"
                # I just learned about `return`, so the usedCache logic is now useless. It's also kind of buggy and returns 1 in case of success.
                # resetcolor
                test -z "$q" && return 0
            }
            ecdbg "usedCache: $usedCache"
            test -z "$usedCache" && {
                #nonexistent path
                fsaydbg Cache NOT found
                local fm_expire=-1
                mkdir -p "$spath"
                test -z "$bp" && {
                    spotdl -f "$spath" -s "$q" && { sleep 1 && songd "$@" } || {
                        songd -d "$@"
                    }
                } || {
                    local bp_name
                    spotdl_dir="$spath" aget sdlg "$bp" "$q:q" '&& bp_name=(./**/*.txt) ' && {
                        local bp_path="$music_dir/${bp_name:t:r:gs/[-_]/ }"
                        mkdir -p "$bp_path"
                        mv "$spath"/*(D) "$bp_path"
                        \rm -r "$spath"
                        ln -s "$bp_path" "$(removeTrailingSlashes "$spath")"
                        sleep 1 && songd "$bp" "$@"
                    } || {
                        songd -d "$@"
                    }
                }
            }
        }
    }
}

function playlist-absolutify {
    local playlists=($@)

    local playlist
    for playlist in ${playlists[@]} ; do
        local orig_dir="${playlist:h}"

        local files
        files="$(cat "$playlist" | prefixer --skip-empty | url-decode)" @TRET
        #: Some playlists need [agfi:url-decode].

        #: @hack Here we redirect some paths to other paths. :D
        files="$(ec "${files}" |
        music_dir="${music_dir}" perl -lpe "
s{^../../../hyperdiva/Songs}{../../Songs}g ;
# Though the music collection in hyperdiva might be more complete? E.g., we don't have =SkullGirls OST= on MB2.

s{/Motion Picture\\'s Soundtracks/More/Disney/}{/Motion Picture's Soundtracks/Disney/}g ;
s{/Disney/Disney Special/}{/Disney/Disney Special Editions/}g ;
s{\Q/Disney/32. 1994 The Lion King [Remastered]/\E}{/Disney/Disney Special Editions/32. 1994 The Lion King [Remastered]/}g ;

s{/Games/More/Rayman Soundtracks/}{/Games/Rayman Soundtracks/}g ;

s{^E:/Downlaods/Torrents/Dls/Jonas Brothers/}{\$ENV{music_dir}/Songs/Foreign/Jonas Brothers/}g ;

s{/Foreign/Selena Gomez/all/}{/Foreign/Selena Gomez/}g ;

s{\Q/Foreign/More/Carly Rae Jepsen - Kiss (Deluxe Edition)/\E}{/Foreign/Carly Rae Jepsen/Carly Rae Jepsen - Kiss (Deluxe Edition)/}
")" @TRET

        files=(${(@f)files})

        local f
        for f in $files[@] ; do
            if [[ "$f" =~ '^([A-Z]:)?/' ]] ; then
                ec "$f"
            else
                grealpath -e -- "${orig_dir}/$f" || true # @STRUE #: too slow
            fi
        done
    done
}

redis-defvar hear_last_playlist
function hear-playlist {
    local playlist_shuffle="${hear_playlist_shuffle:-y}"
    local playlists=("$@")
    local first_playlist="${playlists[1]}"
    if test -z "${first_playlist}" ; then
        if ! first_playlist="$(hear_last_playlist_get)" ; then
            ecerr "$0: no playlist specified"
            return 1
        fi
        playlists=( "${first_playlist}" )
    fi

    assert hear_last_playlist_set "${first_playlist}" @RET
    ##
    local mode="${hear_playlist_mode:-load}"
    #: emacs depends on the default mode being =load=.

    local shuf=''
    if bool "${playlist_shuffle}" ; then
        shuf='--shuffle'
    fi

    local tracks
    tracks="$(playlist-absolutify "${playlists[@]}")" @TRET
    if test -n "$shuf" ; then
        tracks="$(ec "$tracks" | shuf)" @TRET
    fi
    if bool "${hear_playlist_touch}" ; then
        ecgray "$0: touching tracks ..."

        touch-tracks "${(@f)tracks}" @TRET
    fi

    ##
    #: Save tracks in a temp file:
    local tmp
    tmp="$(mktemp)" @TRET
    ec "${tracks}" > "$tmp"

    if [[ "${mode}" == load ]] ; then
        reval-ecgray hear-load-playlist "${tmp}"
        ##
        #: @alt shuffling
        #: Our current shuffling in [agfi:hear-playlist] is better.

        # reval-ecgray hear-shuffle
        # reval-ecgray hear-next  #: to actually skip the fixed first track
        ##
    elif [[ "${mode}" == instance ]] ; then
        reval-ecgray hear-ipc --loop-playlist --playlist="${tmp}"
    else
        ecerr "$0: Unknown mode: ${mode}"
        return 1
    fi
    ##
    #: Don't use mpv's native --shuffle since it MIGHT use autoloaded tracks, also empty string causes a harmless error
    #: k shuffles live in mpv (with MY config :D)
}

function mut {
    music_dir=$HOME'/Downloads/Telegram Desktop' songc --loop ${*:+"$*"}
}

function muf {
    songc --loop ${*:+"$*"}
}

function mub {
    songc --loop-playlist ${*:+"$*"} #alBum
}

function mup {
    playlistc "$@"
}

function mu-gateway {
    local bp=()
    { test "${1}" = "-d" || test "$1" = "-a" || test "$1" = "-p" } && {
        bp+="$1"
        shift
    }
    songd "$bp[@]" --loop-playlist ${*:+"$*"} #Download
}

function muc {
    fz_opts=("$fz_opts[@]" --no-sort) deus songc --loop-playlist "$*"
}

function hear-start-server {
    local f

    f=~mu/'mmisc/Brian Eno/Brian Eno - Calcium Needles.m4a'

    if ! test -e "$f" ; then
        f="$(fd -e mp3 . ~mu/ | head -n1)"
        assert test -e "$f" @RET
    fi

    #: =--idle=yes= keeps the server alive when its playlist empties out.
    #:
    #: Measured, on servers otherwise identical to this one:
    #: - =loadlist= whose entries ALL fail to load -> the playlist is replaced,
    #:   every entry fails, the playlist is exhausted, and with =--keep-open=no=
    #:   (from [agfi:hear-noipc]) and no =--idle= mpv exits, taking
    #:   "$mpv_audio_ipc" with it and breaking every later =hear-*= call.
    #:   This is the [agfi:hear-load-playlist] path.
    #: - A single =loadfile= of a missing file does NOT kill it, even with the
    #:   whole [agfi:hear-loadfile-begin] sequence: =--loop-playlist=inf= keeps
    #:   looping the failed entry.
    #: - =loadlist= of a missing or empty playlist file does not kill it either;
    #:   that fails outright and leaves the previous playlist in place.
    #:
    #: Do NOT move this into [agfi:hear-ipc]; that is also used as a one-shot
    #: instance player (see [agfi:hear-playlist], mode =instance=).
    reval-ec hear-ipc --idle=yes --no-resume-playback --pause --loop-playlist=inf "$f"
    #: We do not want to resume music files.
}
##
function mu-rsp-to {
    : "Usage: mu-rsp-to [host] [rsync-option ...]"
    : "Copy ~mu and the greencase music to the same home-relative paths on HOST."
    : "HOST defaults to \$mu_rsp_to_host; keep that in private config."
    #: [agfi:rsp-safe] never deletes destination-only files; pass =--delete-after= to mirror.
    #: =--links= keeps symlinks as symlinks: =-r= alone skips them, and dereferencing
    #: =~mu/Telegram Desktop= would copy the whole Downloads folder.
    local host="${1:-${mu_rsp_to_host}}"
    if (( $# )) ; then
        shift
    fi
    if [[ -z "${host}" ]] ; then
        ecerr "$0: no host given and mu_rsp_to_host is unset"
        return 1
    fi

    local src rels=()
    for src in "${music_dir}" "${GREENCASE_DIR}" ; do
        if [[ "${src}" != "${HOME}"/* ]] || ! test -d "${src}" ; then
            ecerr "$0: not a directory under HOME: ${src}"
            return 1
        fi
        rels+=("${src#${HOME}/}")
    done

    #: A non-interactive SSH command on macOS gets /usr/bin/rsync (openrsync), which lacks options rsp-safe uses.
    local remote_rsync
    remote_rsync="$(command ssh "${host}" "mkdir -p -- ${(j: :)${(q)rels[@]}} && for r in /opt/homebrew/bin/rsync /usr/local/bin/rsync rsync ; do command -v \"\$r\" && break ; done")" @TRET
    remote_rsync="${remote_rsync##*$'\n'}"
    assert test -n "${remote_rsync}" @RET

    #: Prefer a LAN both machines share: Tailscale may relay through DERP at a
    #: few MB/s even on one LAN. See [agfi:h-rsp-lan-pull] for the tradeoff
    #: (unencrypted on the LAN while it runs); =mu_rsp_to_lan=n= opts out.
    local -a lan=()
    if bool "${mu_rsp_to_lan:-y}" ; then
        lan=(${=$(h-rsp-lan-route "${host}")})
    fi
    if (( ${#lan} == 2 )) ; then
        ecgray "$0: pulling over the shared LAN, ${lan[1]} -> ${lan[2]}"
    fi

    local rel
    for rel in "${rels[@]}" ; do
        if (( ${#lan} == 2 )) ; then
            h-rsp-lan-pull "${host}" "${lan[1]}" "${lan[2]}" "${remote_rsync}" "${HOME}/${rel}" "${rel}" "$@" @RET
        else
            reval-ec rsp-safe --links --rsync-path="${remote_rsync}" "$@" "${HOME}/${rel}/" "${host}:${rel}/" @RET
        fi
    done

    #: Absolute links into this home (=~mu/Telegram Desktop=) would point at a missing
    #: account there. Repoint them at the destination's home; rsync restores the
    #: source's target on every run, so this runs every time. Other links are left alone.
    command ssh "${host}" "sh -s -- ${(q)HOME} ${(j: :)${(q)rels[@]}}" <<'EOF'
old="$1"
shift
for d in "$@" ; do
    find "$HOME/$d" -type l | while IFS= read -r l ; do
        t="$(readlink "$l")"
        case "$t" in
            "$old"/*)
                ln -sfn "$HOME/${t#"$old"/}" "$l" && printf 'relinked: %s\n' "$l"
                ;;
        esac
    done
done
EOF
}
##
function sdlg {
    ecerr "@broken due to breaking changes to spotdl, but now spotdl itself has a better API and sdl is pretty much unnecessary" ; return 1

    #use with aget
    spotdl "$@" && spotdl --no-encode -i m4a -f "${spotdl_dir:-.}/{artist} - {track-name}.{output-ext}"  -l *.txt && {
            mkdir -p ./ghosts/
            mv *.txt ./ghosts/
        }
}

function sdl() {
    ecerr "@broken due to breaking changes to spotdl, but now spotdl itself has a better API and sdl is pretty much unnecessary" ; return 1

    local bp
    { test "${1[1]}" = "-" } && { # || test "$1" = "-a" || test "$1" = "-p" } && {
        bp="$1"
        shift
    }
    test -z "$bp" && {
        nisout spotdl --no-encode -i m4a -f "${spotdl_dir:-.}/{artist} - {track-name}.{output-ext}" -s "$*" } || {
        nisout sdlg "$bp" "$@"
    }
}
##
