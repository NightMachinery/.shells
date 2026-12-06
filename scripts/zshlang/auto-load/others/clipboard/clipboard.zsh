export CLIPBOARD_RECORD_FILE="${CLIPBOARD_RECORD_FILE:-${HOME}/tmp/.clipboard}"
##
function clipboard-record {
    ##
    # @codetoread https://github.com/ms-jpq/isomorphic_copy
    # might have a better way than polling
    ##
    local sleep_power sleep_battery #: @batteryPerformance
    sleep_power=0.25
    sleep_battery=1

    local battery_p=''

    ecdate "$0: Started; file=$(gq $CLIPBOARD_RECORD_FILE)"
    clipboard-removedups
    clipboard-prune @STRUE
    local last_prune="${EPOCHSECONDS}"

    local old paste i counter=0
    while true ; do
        assert pbpaste-plus
        if test -n "$paste[*]" && [[ "$paste[*]" != "$old" ]] ; then
            old="$paste[*]"
            #: Only on a change, so the 0.25 s loop pays the ~12 ms check
            #: once per new item, not on every tick.
            if h-clipboard-record-concealed-p ; then
                ecdate "[${REPLY}]"
            else
                for i in $paste[@] ; do
                    ecdate "Recorded: "
                    ec "$i" | prefixer --skip-empty -a $'\t\t\t\t\t| '
                    ec
                    clipboard-add "$i"
                done
            fi
        fi

        if (( counter % 307 == 0 )) ; then
            if battery-p ; then
                battery_p=y
            else
                battery_p=''
            fi

            var-show battery_p
        fi

        if (( counter == 28800 )) ; then
            counter=0

            ecdate "Maintenance: Deleting duplicates ..."

            clipboard-removedups
        else
            counter=$(( counter + 1 ))
        fi

        #: By the clock rather than the counter, which runs at 1 s on battery.
        if (( EPOCHSECONDS - last_prune >= 3600 )) ; then
            last_prune="${EPOCHSECONDS}"
            clipboard-prune @STRUE
        fi

        if test -n "$battery_p" ; then
            sleep $sleep_battery
        else
            sleep $sleep_power
        fi
    done
}

function h-clipboard-record-concealed-p {
    : "usage: h-clipboard-record-concealed-p
Succeed when the current clipboard item must not be recorded; REPLY says why."
    #: Password managers mark secret items with pasteboard types (see
    #: swift/pasteboard_concealed.swift and nspasteboard.org). Fails closed:
    #: if the check itself fails, the item is skipped too, with its own message.
    #:
    #: The check runs a few ms after pbpaste read the item. If a concealed item
    #: is replaced by a normal one inside that window, the concealed text would
    #: be recorded; a person cannot copy twice that fast.
    REPLY=''
    if ! isDarwin ; then
        return 1
    fi

    local ret=0
    pasteboard_concealed.swift || ret=$?
    if (( ret == 0 )) ; then
        return 1
    elif (( ret == 10 )) ; then
        REPLY='concealed item skipped'
    else
        REPLY="pasteboard check failed (exit ${ret}); item skipped"
    fi
    return 0
}

function clipboard-add {
    : "usage: clipboard-add <text>
Append <text> (NUL-separated entries allowed) to the clipboard history."
    local i="$*" file="$CLIPBOARD_RECORD_FILE"
    #: `keep' stamps the entries as seeds that clipboard-prune never drops.
    local keep_p="${clipboard_add_keep_p:-n}"
    assert-args file @RET
    if test -z "$i" ; then
        return 0
    fi

    awaysh pbcopy-remote-from-local
    #: @securityRisk This can send sensitive info to remote servers.

    if ! test -e "$file" ; then
        ( umask 077 && : >> "${file}" ) || return $?
        clipboard-init
    fi

    sync-append "$file" $'\0'"$i" @TRET

    local stamp="${EPOCHSECONDS}"
    if bool "${keep_p}" ; then
        stamp=keep
    fi
    h-clipboard-stamps-add "${stamp}" "${i}" @STRUE
}

function h-clipboard-stamps-add {
    : "usage: h-clipboard-stamps-add <stamp> <entries>
Record <stamp> for each NUL-separated entry in the history's stamps file."
    #: The history file has no room for timestamps that its readers (fzf
    #: --read0, clipboard-tail) would not show or copy, so they live beside
    #: it, one `<stamp> TAB <sha256 of the entry>' line per entry. <stamp> is
    #: an epoch second, or `keep' for seed entries. See clipboard-prune.
    local stamp="${1}" entries="${2}"
    local file="${CLIPBOARD_RECORD_FILE}"
    assert-args stamp file @RET
    local stamps_file="${file}.stamps"

    local -a hashes
    hashes=( ${(f)"$(ecn "${entries}" |
        command perl -MDigest::SHA=sha256_hex -0 -ne 'chomp; print sha256_hex($_), "\n" if length')"} ) @TRET
    if (( ${#hashes} == 0 )) ; then
        return 0
    fi

    if [[ ! -e "${stamps_file}" ]] ; then
        #: Hashes of short secrets can be brute-forced, so keep it private.
        ( umask 077 && : >> "${stamps_file}" ) || return $?
    fi
    local tab=$'\t'
    sync-append "${stamps_file}" "${(pj.\n.)${(@)hashes/#/${stamp}${tab}}}"$'\n' @TRET
}

function clipboard-prune {
    : "usage: clipboard-prune [<days>]
Drop clipboard history entries recorded more than <days> (default 4) days ago."
    #: Age comes from the stamps file (see h-clipboard-stamps-add). An entry
    #: with no stamp (written before stamps existed, or by an old copy of this
    #: code) is stamped now, so it goes <days> days later. On the first run,
    #: the seed entries of clipboard-init (emails, emoji) are stamped `keep'
    #: before that, so they stay.
    #:
    #: Both files are rewritten under their flocks into new files made with
    #: umask 077 and renamed over the old ones, so they stay 0600 and a crash
    #: leaves either the old or the new file.
    local days="${1:-${clipboard_prune_days:-4}}"
    local file="${CLIPBOARD_RECORD_FILE}"
    assert-args file @RET
    local stamps_file="${file}.stamps"

    if [[ ! "${days}" =~ '^[0-9]+$' ]] ; then
        ecerr "$0: <days> must be a whole number: ${days}"
        return 2
    fi
    if [[ ! -e "${file}" ]] ; then
        return 0
    fi

    if [[ ! -e "${stamps_file}" ]] ; then
        ( umask 077 && : >> "${stamps_file}" ) || return $?
        h-clipboard-stamps-add keep "$(h_clipboard_seed_entries_fetch_p=n h-clipboard-seed-entries)" @RET
    fi

    local script='
use strict; use warnings;
use Fcntl qw(:flock);
use Digest::SHA qw(sha256_hex);
my ($file, $stamps_file, $cutoff, $now) = @ARGV;
open(my $rfh, "<", $file) or die "clipboard-prune: $file: $!\n";
flock($rfh, LOCK_EX) or die "clipboard-prune: flock: $!\n";
open(my $sfh, "<", $stamps_file) or die "clipboard-prune: $stamps_file: $!\n";
flock($sfh, LOCK_EX) or die "clipboard-prune: flock: $!\n";
my (%keep, %t);
while (my $l = <$sfh>) {
    chomp $l;
    my ($s, $h) = split /\t/, $l, 2;
    next unless defined $h && $h =~ /\A[0-9a-f]{64}\z/;
    if ($s eq "keep") { $keep{$h} = 1 }
    elsif ($s =~ /\A[0-9]+\z/) { $t{$h} = $s if !defined $t{$h} || $s > $t{$h} }
}
binmode $rfh;
my $all = do { local $/; <$rfh> } // "";
my (@out, %stamp_of, @order);
my ($dropped, $stamped) = (0, 0);
for my $e (split /\0/, $all) {
    next if $e eq "";
    my $h = sha256_hex($e);
    my $s;
    if ($keep{$h}) { $s = "keep" }
    elsif (defined $t{$h}) {
        if ($t{$h} < $cutoff) { $dropped++; next }
        $s = $t{$h};
    }
    else { $s = $t{$h} = $now; $stamped++ }
    push @out, $e;
    push @order, $h unless exists $stamp_of{$h};
    $stamp_of{$h} = $s;
}
my ($rtmp, $stmp) = ("$file.prune.$$", "$stamps_file.prune.$$");
eval {
    open(my $o, ">", $rtmp) or die "$rtmp: $!\n";
    binmode $o;
    print $o join("\0", @out) or die "$rtmp: $!\n";
    close($o) or die "$rtmp: $!\n";
    open(my $so, ">", $stmp) or die "$stmp: $!\n";
    print $so "$stamp_of{$_}\t$_\n" for @order;
    close($so) or die "$stmp: $!\n";
    chmod(0600, $rtmp, $stmp) == 2 or die "chmod: $!\n";
    rename($stmp, $stamps_file) or die "$stamps_file: $!\n";
    rename($rtmp, $file) or die "$file: $!\n";
    1;
} or do { my $err = $@; unlink($rtmp, $stmp); die "clipboard-prune: $err" };
printf "kept %d, dropped %d older than the cutoff, stamped %d new\n", scalar(@out), $dropped, $stamped;
'
    local out
    out="$(umask 077 && command perl -e "${script}" -- "${file}" "${stamps_file}" \
        "$(( EPOCHSECONDS - days * 86400 ))" "${EPOCHSECONDS}")" @RET
    ecdate "$0: ${out}"
}

function clipboard-delall {
    local file="$CLIPBOARD_RECORD_FILE"
    assert-args file @RET

    reval-ec command rm -rf "$file" "${file}.stamps"
    # reval-ec clipboard-init
}

function clipboard-init {
    local file="$CLIPBOARD_RECORD_FILE"
    ( umask 077 && : >> "${file}" ) || return $? # ensures that we won't get into a loop

    clipboard_add_keep_p=y clipboard-add "$(h-clipboard-seed-entries)"
}

function h-clipboard-seed-entries {
    : "usage: h-clipboard-seed-entries
Print the entries clipboard-init seeds the history with, NUL-separated."
    #: Emails and text emoji from the attic, and every Unicode emoji. With
    #: h_clipboard_seed_entries_fetch_p=n, a missing emoji repository is not
    #: cloned.
    local fetch_p="${h_clipboard_seed_entries_fetch_p:-y}"
    local i

    if test -e "$attic_emails"; then
        for i in "${(@ps.\C-^.)$(cat "$attic_emails")}" ; do
            ecn "$(trim "$i")"$'\0'
        done
    fi

    if test -e "$attic_temoji"; then
        for i in "${(@ps.\C-^.)$(cat "$attic_temoji")}" ; do
            i=( "${(@f)i}" )
            ecn "${i[1]}"$'\C-^\t\t'"${i[2]}"$'\0'
        done
    fi

    while true ; do
        local emoji_json
        # emoji_json="$(ffz-get unicode-emoji-json)/data-by-emoji.json" @TRET
        emoji_json=~cod/misc/unicode-emoji-json/data-by-emoji.json
        if  test -e "$emoji_json" ; then
            # https://github.com/muan/unicode-emoji-json
            # https://gitlab.com/NightMachinary/unicode-emoji-json
            if test -e "$emoji_json" ; then
                cat "$emoji_json" | jq -r --nul-output --arg sep $'\C-^\t\t' 'keys[] as $k | "\($k)\($sep)\(.[$k] | .name + " (" + .group +" EMOJIS)" )"'
            else
                ectrace "emoji_trace does not exist" "$emoji_json"
            fi

            break
        elif ! bool "${fetch_p}" ; then
            break
        elif isMe ; then
            pushf ~cod/misc @RET
            {
                assert git clone git@gitlab.com:NightMachinary/unicode-emoji-json.git @RET
                assert z-add "$(grealpath -- ./unicode-emoji-json)" @RET
            } always { popf }
        else
            break
        fi
        done
}

function clipboard-removedups {
    local file="$CLIPBOARD_RECORD_FILE"
    assert-args file @RET

    # `gtac --separator='\0'` was buggy :|
    local tmp="$(gmktemp)"
    cat "$file" | sponge | duplicates-clean-nul > "$tmp" || {
        ectrace
        return $?
    }
    assert flock "$file" mv "$tmp" "$file" @RET # flock is necessary or we can lose the file with parallel 'clipboard-add's
    ecgray "$0: completed"
}
##
function clipboard-fz-raw {
    local copy="${clipboard_fz_copy}"
    local opts=("${@:-}")
    if [[ "$opts[-1]" == -* ]] ; then
        #: `fzp' needs the last arg to be a query.
        opts+=''
    fi

    local res
    res="$(<$CLIPBOARD_RECORD_FILE fzp --read0 --tac --exact --tiebreak=index --height='80%' "${opts[@]}")" @RET

    if test -z "$copy" ; then
        ecn "$res" | cat-copy-rtl-if-tty
    else
        if bool $copy ; then
            assert pbcopy "$res"
        fi

        ecn "$res" |
            cat-rtl-streaming-if-tty
    fi
}
alias cl='clipboard-fz-raw --height="100%"'

function clipboard-fz() {
    unset out # @global

    bella_zsh_disable1
    out=(${(@0)"$(clipboard_fz_copy=no clipboard-fz-raw --print0 "${@:-}")"}) @RET # do NOT preserve empty elements; there are stuff with line endings in a single element in some cases

    local i tmp
    for i in {1..${#out}} ; do
        tmp=( ${(@ps.\C-^\t\t.)out[$i]} )
        if (( $#tmp == 2 )) ; then
            out[$i]="$tmp[1]"
        fi
    done
}

function clipboard-fz-widget {
    local res i tmp

    zle-print-dots
    {
        clipboard-fz
        local res=("${out[@]}") ; unset out

        if (( ${#res} >= 2 )) ; then
            res="$(gq "$res[@]")"
        else
            res=${res[*]}
        fi
        LBUFFER="${LBUFFER}${res}"
        assert pbcopy "$res"
    } always {
        zle redisplay
    }
}
##
function iloop-clipboard() {
    @opts e clipboard-fz en y t Clipper @ iloop "$@"
}

function activate-iloop2-clipboard() {
    kitty-send $'\C-c\n'"iloop2-clipboard"
    input-lang-push en
}

function iloop2-clipboard() {
    sout clipboard-fz --height='100%' "${@:-}" @RET
    out="${(j..)out}"
    if test -n "$out" ; then
        silent pbcopy "$out" || {
            ectrace "pbcopy failed" # do NOT print out to the terminal, it can break it
            continue
        }
    fi
    hs-hyper-m
    input-lang-pop
    if test -n "$out" ; then
        hs-cmd-v
    fi
}
##
function iloop-chis() {
    : "@alt omnibar (o, O) of vimium does pretty much the same thing"
    : "@design we can also use polling and record Chrome's history ourselves ala clipboard-record."

    @opts e [ sout @opts rg '' @ chis ] t CHIS @ iloop "$@"
}
function iloop() {
    local engine=("${iloop_e[@]}") title="${iloop_t:-iloop}" prompt1="${iloop_p1:-ready: }" en_only="${iloop_en}"
    assert-args engine @RET

    tty-title "$title"
    bella_zsh_disable1

    local q sleep
    local rn=1
    # if bool $en_only ; then
    #     rn=3
    # fi
    {
        while true ; do
            if [[ "$prompt1" == "MAGIC_SKIP" ]] ; then
                q=''
                sleep=y
            else
                ecn $'\n'"$prompt1"
                read -k "$rn" q # you can press any whitespace to just trigger fzf
                # reading more allows for changing the letters into en
                sleep 0.2
                q="${q}$(pipe-get-nb < /dev/tty)"
                if bool $en_only ; then
                    # (input-lang-push en)
                    q="$(ecn "$q" | per2en)"
                fi
                sleep=''
            fi
            if [[ "${q[1]}" == ('^'|'\') ]] ; then
                # See kitty-esc
                read -e q # empty the buffer
                continue
                ##
                q=''
            fi
            reval "$engine[@]" "${@}" "$(trim "$q")" || {
            # clipboard-fz --bind "change:reload:$(gq cat "$CLIPBOARD_RECORD_FILE")" "${@:-}" || {
                # reload resets selections https://github.com/junegunn/fzf/issues/2441
                test -n "$sleep" && sleep 0.2
                continue
            }
            out="${(j..)out}"
            if test -n "$out" ; then
                assert pbcopy "$out" || continue
            fi
            if isKitty ; then
                hs-hyper-x
            else
                hs-hyper-x
            fi
            if test -n "$out" ; then
                hs-cmd-v
            fi
        done
    } always {
        tty-title "$PWD"
    }
}
##
function reval-paste-copy {
    cat-paste-if-tty | reval "$@" | pbcopy-ask
}
aliasfn pbpaste-transform reval-paste-copy
alias pope="reval-paste-copy"

function pbcopy-ask {
    in-or-args2 "$@"
    ec-sep-h
    ec "$inargs[*]" | bat --style=plain --paging=never
    if ask "Copy?" Y ; then
        pbcopy "$inargs[*]"
        return $?
    else
        return 1
    fi
}
alias pca="pbcopy-ask"
##
function clipboard-add-quoted() {
    local cmd="$(gq "$@")" os_copy="${clipboard_add_quoted_os}"

    if bool $os_copy ; then
        ecbold "Copied: $cmd"
        pbcopy "$cmd"
    else
        clipboard-add "$cmd"
    fi
}

function pbcopy-z {
    if (( ${#@} >= 1 )) ; then
        @opts os y @ clipboard-add-quoted "$@"
    else
        local cmd="$(hist-last 1)"

        ecbold "Copied: $cmd"
        pbcopy "$cmd"
    fi
}
# alias pcz='pbcopy-z'
##
function clipboard-add-files {
    if isDarwin ; then
        pbadd $@
        # will be added to our own clipboard via the recorder
    else
        local i
        for i in $@ ; do
            i="$(grealpath -e -- "$i")" @TRET

            clipboard-add "$i"
        done
    fi
}
alias pba='clipboard-add-files'
##
function clipboard-send-6030 {
    in-or-args "$@" |
        socat - TCP:127.0.0.1:6030
}
##
function clipboard-tail {
    cat $CLIPBOARD_RECORD_FILE |
        gtail --zero-terminated "$@" |
        prefixer -i'\x00'
}

function clipboard-last {
    clipboard-tail -n1
}
##
