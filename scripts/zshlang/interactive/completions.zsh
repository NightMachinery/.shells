## external sources:
# [[id:cf763f59-db43-4712-b186-bd4143833092][libraries/completion.org]]
##
# 'bit is an experimental modernized git CLI built on top of git' https://github.com/chriswalz/bit
complete -o nospace -C /Users/evar/go/bin/bitcomplete bit # needs bashcompinit
##
# this generates generic completions from the manpage, but it is incomplete, e.g., `--check-certificate` is not detected for aria2c
compdef _gnu_generic aria2c
##
# Just reuse eval's engine
# function comp-reval() {
#     if (( $#words <= 2 )) ; then
#         _which "$@"
#         return $?
#     else
#         local subcommand=$words[2]
#         local words=("${(@)words[2,-1]}")
#         ((CURRENT = CURRENT -2))
#         local compfun="_${subcommand}"
#         (( $+functions[$compfun] )) || compfun=_files
#         service="$subcommand" $compfun
#         local ret=$?
#         return $ret
#     fi
# }
##

function comp-wh-set() {
    comp-set '=which' "$@"
}

function comp-set() {
    (( $#@ >= 1 )) || {
        ectrace "Not enough args"
        return 1
    }
    local engine="$1" ; shift

    local i j
    for i in $@ ; do
        unset out
        preEnhNames "$i"
        for j in $out[@] ; do
            if [[ "$engine" == '='* ]] ; then
                compdef "$j""$engine"
            else
                compdef "$j" "$engine"
            fi
        done
    done
}
comp-wh-set cee ceer whichm whdeep whdeep-words wh whh whz lesh emn ffman ffcommands rp tldr agf agfi agfi-ni ags h_noglob_agsi pxaify-fn pxaify-command pxify-command # realpath2

comp-set '=typeset' var-show

comp-set '=eval' ruu reval reval-to llm-run reval-to-llm reval-to-flash reval-to-argon reval-to-luna reval-to-terra reval-to-sol reval-to-astra reval-to-opus rgeval revaldbg loop reval-ec reval-copy seval geval eval-memoi memoi-eval eval-timeout reval-timeout reval-2json reval-retcode fi-rec assert hyperfine hfd hfz para parad brishz bsh onlc onlm run-on-each re-async redo inargs-gen inargsE-gen filterE-gen filter filter0 p enh-addfinder pf pope clipboard-add-quoted pcz printz-quoted pf px proxychains4 bell-auto bell-repeat time2 silence serr sout sdbgerr soutdbg soutdbg serrdbg mn lesh inplace-io jcolor jah jahun ansi2img withemc1 withemcgui openai-complete-with-prompt with-lab-gemini xz
#: `xz' is ours (an alias for `\noglob llm-run'), but the name collides with the
#: xz COMPRESSOR, and zsh ships `_xz' for that. The alias shadows the binary when
#: you run it, but not when you complete it: `_comps[xz]' stayed `_xz', so
#: `xz <TAB>' offered files to compress rather than llm-run's prompt functions.
#: Listing it here overrides that.
#:
#: That fixes the BARE form only. Zsh expands an alias before completing it just
#: in COMMAND POSITION -- the first word of the line -- so `xz <TAB>' is completed
#: as its expansion, while in `reval xz <TAB>' or `with-lab-gemini xz <TAB>' the
#: word is never expanded and the alias contributes nothing. Nothing in this file
#: can change that; it is where the completion system expands, not which completer
#: a name is bound to. Write the bare form when you want completion.
#:
#: The general trap: `comp-set' keys on the NAME, so an alias whose name matches
#: a real command silently keeps the real command's completion. Shadowing at
#: execution time does not shadow at completion time.
#:
#: See `docs/zsh-completion-aliases.md'.
# @todo8 '@opts' needs a custom completor that feeds the items after '@' to the evil completor
##
comp-set '=rsync' rsp rspb rspbm rspm rsp-safe rsp-safe2 rsp-dl rsp-mv
compdef _directories tealy-mv-movies tealy-mv-audiobooks
##
#: Video extensions mpv plays that `video_formats' leaves out. Completion only:
#: `video_formats' also drives the suffix aliases, where `ts' would send every
#: `./x.ts' (TypeScript) to mpv.
typeset -ga mpv_completion_extra_formats=( m4v ts m2ts mts wmv ogv 3gp vob f4v divx )
typeset -ga playlist_formats=( m3u m3u8 pls cue )

function _media_files {
    #: Files the players take: audio, video and playlists (any letter case),
    #: plus directories to walk into. Images are left out: mpv shows them, but
    #: offering them would bury the media in a folder of covers.
    local -a exts=( ${audio_formats[@]} ${video_formats[@]} ${mpv_completion_extra_formats[@]} ${playlist_formats[@]} )
    exts=( ${(u)exts} )
    _files -g "*.(#i)(${(j.|.)exts})(-.)"
}

function _playlist_files {
    _files -g "*.(#i)(${(j.|.)playlist_formats})(-.)"
}

#: `m' is an alias of `mpv-progress' and `pat' of `play-and-trash': zsh completes
#: an alias in command position as its expansion, so the targets are listed.
compdef _media_files mpv command-mpv mpv-progress mpv-noconfig mpv-tag mpv-notag mpvn mpv-noidle \
    play-and-trash mpv-loadfile mpv-open \
    hear hear-noipc hearinvisible heari hearinvisible-fast hear-loadfile hear-open hlo hear-loadfile-begin
compdef _playlist_files hear-load-playlist
##
rexa "compdef _=ls" pbadd mv # mv had a bug I think?
# rexa "compdef _=man" mn # @alt =eval
((${+commands[rclone]})) && silent rexa "compdef _=rclone" rcr
# rexa "compdef _=xargs"
##
# isExpensive && {
#     [[ -e $asdf_dir ]] && . $asdf_dir/etc/bash_completion.d/asdf.bash
# }
##
silent comp-set '=brew' bii # might not be present on Linux
##
function _indir() {
    # BEWARE: This completion function has a rather creepy eval in it.

    ## Special vars:
    #  words: 1:function 2:directory 3:pattern
    #  CURRENT: number of words
    #  curcontext (idk)
    #  service: seemingly name of first arg?

    local diract=$words[2]
    # dbg dvar diract
    local dirdir="$(eval print -nr -- $diract)"
    local subcommand=$words[3]

    # dbg re dvar words CURRENT dirdir diract

    local words=( "${(@)words[3,-1]}" )
    ((CURRENT = CURRENT -2))

    # ec -------
    # dbg re dvar words CURRENT dirdir diract

    local OLDPWD=$PWD
    local PWD=$dirdir

    local compfun="_${subcommand}"
    (( $+functions[$compfun] )) || compfun=_files
    cdz $PWD || return 0 # returning non-zero causes some retries which we don't want.
    {
        service="$subcommand" $compfun
        local ret=$?
    } always {
        cd $OLDPWD
    }
    return $ret

}
compdef _indir indir
## foo has grouped completions:
_foo() {
    A=( -h --help foo bar baz )
    compadd -J group1 -X expl1 -x msg1 -a A
    B=( clown-fish hippo )
    compadd -J group2 -X expl2 -x msg2 -a B
}
function foo { echo $* }
compdef _foo foo
##
if test -n "${commands[kitty]}" ; then
    kitty + complete setup zsh | source /dev/stdin
fi
##
function _words {
    # @bug "$words[-1]" always selects the last arg, but we want the current arg instead

    _values 'words' "${(f@)$(cat "$WORDLIST0" | rg "$words[-1]")}"
}
compdef _words sp spi ffdict ffdict-wn sdc di dwn

function h-words-complete {
    local wordlist="$1" dic_dir="$2" transform=("${@[3,-1]}")

    h-wordlist-ensure "$wordlist" "$dic_dir" || return $?

    local cur="$words[-1]"
    if (( ${#transform} )) ; then
        cur="$(reval "${transform[@]}" "$cur")"
    fi

    _values 'words' "${(f@)$(cat "$wordlist" | rg "$cur")}"
}
function _words_de {
    h-words-complete "$WORDLIST_DE" "$HOME"/.stardict/dic-de
}
function _words_fa {
    h-words-complete "$WORDLIST_FA" "$HOME"/.stardict/dic-fa en2per
}
compdef _words_de sdcde sdcde-fancy sdcde-plain sdcde-ansi sdcde-w3m sdcde-glow
compdef _words_fa sdcfa
##
function _opts_completion {
    local at_index=${words[(i)@]}

    if (( at_index <= $#words )); then
        #: If @ is present in the command line
        shift $((at_index)) words
        (( CURRENT -= at_index ))

        #: Use _complete for full completion capabilities.
        _complete
        # _normal
        #: I don't know which of =_normal= or =_complete= is better here, both work.
    else
        #: Try to complete file names.
        _files
    fi
}

compdef _opts_completion @opts
##
