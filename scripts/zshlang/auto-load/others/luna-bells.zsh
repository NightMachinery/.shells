##
#: * See $nightNotes/cheatsheets/zsh/bells.org
#:
#: * We cache the results of some of the expensive macros like this:
#: =wh bell-lm-mhm| perl -ple 's|\Q$ENV{GREENCASE_DIR}\E|\$GREENCASE_DIR|gi'" ; s/'/\"/g "|cat-copy=
###
typeset -g LUNA_LOG=~/tmp/.luna_log
###
# return 0
if isNotExpensive ; then
    #: This single file costs a second of loading time :|
    #: [jalali:1401/09/07/02:19] @M2 after some optimizations, takes ~0.5s
    #: Update: now ~7s
    return 0
fi
###
function luna-log-tail {
    (
        tail -f "${LUNA_LOG}" |
            {
                perl -e '
                    $| = 1; #: Disable output buffering for STDOUT
                    my $buf = "";
                    my $line = "";
                    while (sysread(STDIN, $buf, 1)) {
                        if ($buf eq "\r" || $buf eq "\n") {
                            print $buf;
                            exit 0 if $line =~ /(?i)done/;
                            $line = "";
                        } else {
                            $line .= $buf;
                            print $buf;
                        }
                    }
                '
                exit
            }
    )
}
aliasfn lunalog luna-log-tail
aliasfn llog luna-log-tail

function luna-skip-reset {
    luna_skipped_set 0
}

function h-lunaquit-force-skip-reset {
    h-disallow-interactive-call @RET

    h-lunaquit-force
    luna-skip-reset
}

function lunaquit-force-skip-reset {
    lunaquit-force
    luna-skip-reset
}
alias lqs='lunaquit-force-skip-reset'
##
function lunar {
    tmuxnewsh2 deluna reval-notifexit deluna ${deluna} # timeout of deluna
    # lo_min should include the rest time as well, as the bells are sounded in the background currently.
    lo_s=$((60*${lo_min:-50})) lo_noinit=y lo_p=${lo_p:-~/tmp/.luna} loop "$@"
}

function luna {
    lunar pmset displaysleepnow
}
##
function luna-skip-p {
    if meeting-p || focus-do-not-disturb-p ; then
    # if meeting-p ; then
        return 0
    fi

    mpv-frontmost-p
}

function lunas {
    : "lo_min=20 luna_duration=60 lunas"

    # local lo_min="${1:-$lo_min}"

    lunar luna-advanced-bell
    display-gray-off #: probably redundant
}

function luna-advanced-bell {
    awaysh-bnamed LUNA_MARKER reval-env \
        luna_duration="${luna_duration}" \
        h_luna-advanced-bell
}

redis-defvar luna_signal1
redis-defvar luna_skipped

#: The skip count is one running number reported from two branches below, so
#: both raise it under the same id and the band is rewritten in place rather
#: than leaving a column of stale counts.
typeset -g luna_skip_alert_id='luna-skip'

function h_luna-advanced-bell {
    #: @warn Env vars should be forwarded in [[agfi:luna-advanced-bell]]
    ##
    setopt localtraps
    # So I don't understand these all that well, but here is my guess:
    trap "" INT # disables INT handling in this function, so we don't quit by INT

    local duration="${luna_duration:-180}"
    local signal1="$(luna_signal1_get)"
    luna_signal1_del
    local skipped="${$(luna_skipped_get):-0}"
    local res
    res=$(( skipped + 1 )) || ectrace
    assert luna_skipped_set "$res"

    (
        local bell_awaysh=no hear_loudidle=no i
        if luna-skip-p ; then
            display-gray-on

            if true ; then
                if (( skipped >= 1 )) ; then
                    alert_dur=0.5 alert_id="$luna_skip_alert_id" alert "LUNA/skip: ${skipped}"
                fi
            else
                if (( skipped >= 1 )) ; then
                    tts-gateway "CRITICAL: You are at your ${skipped}th skip"
                fi
                alert_dur=10 alert_id="$luna_skip_alert_id" alert "LUNA/skip: ${skipped}"
                sleep 10 #: keeps screen gray
            fi
        elif true ; then
            if (( skipped >= 1 )) ; then
                display-gray-on-v1
                sleep 2 #: to wait for the macOS popup to fade
                alert_dur=4 alert_id="$luna_skip_alert_id" alert "LUNA/skip: ${skipped}"
            else
                display-gray-on
            fi

            fnswap isColor True sleep-neon "${duration}" > "${LUNA_LOG}"
        else
            display-gray-on
            sleep 20 #: gives us time to finish our work or cancel the alarms

            if (( skipped >= 1 )) ; then
                brishz awaysh lunaquit-monitor '' ''
                for i in {1..3} ; do
                    alert_color=red-pulse-1 alert_id="$luna_skip_alert_id" alert "LUNA/skip: ${skipped}"
                    tts-gateway "CRITICAL: You are at your ${skipped}th skip"
                    bell-hp3-be-careful-harry
                    bell-helicopter 20
                    bell-lm-amiindanger
                done
            else
                if [[ "$signal1" == flash ]] ; then
                    alert_dur=10 alert 'LUNA: take a break'
                else
                    local count=25
                    # I did not find out how BTT knows whether there is sth playing. Anyhow, mpv-get works as long as you don't play multiple videos simultaneously, and is cross-platform.
                    if [[ "$(mpv-get pause)" == 'false' ]] ; then
                        # fsay "Luna sees MPV"
                        bell-luna-mpv
                    else
                        redo bell-luna "$count"
                    fi
                fi
            fi
        fi
    ) # this is a new process so it has its own signal handling and so does quit on INT
    # 25  1:23.87 total
    # each is about 3.5s



    display-gray-off-v1
    display-gray-off
    luna_skipped_set 0
    ecdate "Luna iterated."
}

function browser-focus-p {
    @darwinOnly

    local frontapp
    frontapp="$(frontapp-get)" @RET

    [[ "${frontapp}" == "${CHROME_BUNDLE_IDENTIFIER:-$browser_default_bundle_id}" ]]

    #: We CAN check other browsers, too, but is it useful?
    #: [agfi:browser-current-match-p] only checks the default.
}

function browser-current-match-p {
    {
        browser-current-url
        # arc-current-url
        # edge-current-url
    } | rg --ignore-case --quiet "$@"
}

function sharif-vc-p {
    browser-current-match-p '^https://vc\.sharif\.edu'
}
aliasfn sharif-vc-is sharif-vc-p

function meeting-p {
    local urls
    urls="$(browsers-running-urls)" @RET
    #: A here-string avoids a successful match becoming SIGPIPE under pipefail.
    command rg --ignore-case --quiet '^https://(vc\.sharif\.edu|meet\.google\.)' <<< "${urls}"
}

function bell-avarice {
    bella_zsh_disable1

    # fsay "disquiet creatures of avarice have risen yet again ..."
    @opts v 70 @ hearinvisible-mpv "$(rndarr $NIGHTDIR/resources/audio/luna/$~audioglob)"
}

function bell-luna-mpv {
    bella_zsh_disable1

    @opts v 100 @ hearinvisible-mpv "$(rndarr $NIGHTDIR/resources/audio/luna_mpv/$~audioglob)"
}

function bell-toy {
    bella_zsh_disable1

    # say "disquiet creatures of avarice have risen yet again ..."
    @opts v 140 @ hearinvisible "$(rndarr $GREENCASE_DIR/toystory2/**/$~audioglob)"
}

function greencase_audio_init {
    typeset -g greencase_audio_init

    { test -z "$greencase_audio_init" || test -n "$*" } && {
        greencase_audio=( $GREENCASE_DIR/**/$~audioglob )
        greencase_audio_init=y
    }
}

function bell-greencase {
    ##
    # @retiredtodo this doesn't result in a constantish duration, so we'll need additional code to check the duration in a while loop in luna-advanced-bell
    #
    ## Perf:
    # The delay is in the files themselves, these below have same time and both sound delayed:
    # time (@opts v 70 @ hearinvisible '/Users/evar/Base/Music/greencase/PC Computer - Portal 2 - Turret/turretlaunched05.wav')
    # time (hearinvisible '/Users/evar/Base/Music/greencase/PC Computer - Portal 2 - Turret/turretlaunched05.wav')
    ##
    bella_zsh_disable1

    greencase_audio_init
    reval-ec @opts v 140 @ hearinvisible "$(rndarr $greencase_audio[@])"
}

aliasfn bell-luna bell-avarice
# aliasfn bell-luna bell-greencase
##
function lunaquit {
    : "Global outputs: out"

    bella_zsh_disable1

    out=""

    local gray="${lunaquit_grayoff:-y}"

    loop-startover ~/tmp/.luna "$@" @TRET

    if bool $gray ; then
        display-gray-off-v1
        display-gray-off
    fi

    local pids
    pids="$(pgrep LUNA_MARKER)" || return 0
    [[ "$pids[*]" =~ '^\s*$' ]] && return 0
    out="$pids"
    ec "$pids" | inargsf reval-ec serr kill-withchildren || true
}

function h-lunaquit-force {
    h-disallow-interactive-call @RET

    lunaquit ; pkill LUNA ; sleep 1 && kill-marker-luna-timer-late
}

function h-lunaquit-force-dynamic {
    # bb_say_speed=1 fsay2 'sustain not crucify; great evil lies ahead!'
    # tts-glados1-cached 'sustain not crucify; great evil lies ahead!'

    if ! isBrish ; then
        ecgray "$0: only callable from within brishgraden"
        return 1
    fi

    h-lunaquit-force || true
}

function lunaquit-force {
    bella_zsh_disable1

    if friction-type ; then
        #: This forces the updated version to be used, which allows us to dynamically swap the function called from any terminal session.
        brishz h-lunaquit-force-dynamic
    fi
}

function lunaquit-monitor {
    # @todo make this single-instance

    local finished=''
    trapexits
    {
        (
            local rest_dur="${1:-100}" lq_dur="${2:-240}"

            local i idle recent_idle=0
            mark-me "$0"
            for i in {1..${lq_dur}} ; do
                idle="$(idle-get)"
                if (( idle > recent_idle )) ; then
                    recent_idle="$idle"
                fi
                sleep 1
            done
            if (( recent_idle >= rest_dur )) ; then
                display-gray-off
                luna_skipped_set 0
                if (( idle <= 10 )) ; then
                    # tts-glados1-cached 'Good job'
                    bell-lm-mo-welldone
                fi
            else
                # awaysh-bnamed BELL_EVACUATE_MARKER bell-evacuate
                bell-evacuate
            fi
            mark-me zsh
        ) && finished=y # commenting this line might be better, as deluna will kill the timer-late anyway on inactivity
    } always {
        kill-marker-luna-timer-late
        if test -z "$finished" ; then
            mark-me "LUNA_MONITOR_TIMER_LATE"
            timer-late 0
        fi
        trapexits-release
    }
}
function kill-marker-luna-timer-late {
    kill-marker "LUNA_MONITOR_TIMER_LATE" -9
}

function bell-evacuate {
    kill-marker-luna-timer-late

    #: Up for the whole sequence below (4 iterations of ~46s), pinned so other
    #: bands cannot push it off. Bands take no clicks, so it comes down with the
    #: sequence; its lifetime only bounds a run that was killed.
    local evacuate_alert_id='luna-evacuate'
    alert_dur=300 alert_pinned=y alert_color=red-pulse-1 alert_id="$evacuate_alert_id" \
        alert 'EVACUATE: you did not rest. Step away from the machine.'

    {
        local bell_awaysh=no hear_loudidle=no i
        for i in {1..4} ; do # each iter takes ~46s
            bell-sc2-personnel-must-evacuate
            bell-sc2-zerg-detected
            bell-sc2-will-face-justice
            bell-sc2-personnel-must-evacuate
            bell-helicopter
            bell-sc2-my-sins
            bell-sc2-extreme-zerg-infestation
            bell-sc2-personnel-must-evacuate
            bell-sc2-containment-breach
            bell-sc2-personnel-must-evacuate
            bell-sc2-my-sins
            bell-sc2-containment-breach
        done
    } always {
        silence hs-alert-dismiss "$evacuate_alert_id" || true
    }
    display-gray-off # if you're still here, I doubt keeping the display gray will be able to help you any. :(
}

function lunaquit-quick {
    # if there is no LUNA process around, we'll do nothing:
    local out
    # @opts grayoff no @ lunaquit
    lunaquit

    if test -n "$out" ; then
        brishz awaysh lunaquit-monitor "$@" # it marks itself
        # bell-lm-amiindanger
    fi
    display-gray-off
}
aliasfn lq lunaquit-quick
##
redis-defvar last_idle_time

function last-idle-reset {
    last_idle_time_set "${EPOCHREALTIME}"
}
alias li='last-idle-reset'

function deluna {
    local nonce
    nonce="$(oneinstance-setup $0)" || return 1
    local timeout="${1:-180}" # 150 is good for PC work, but 800 might be better for reading, as the screen dims in 10 minutes

    ec "deluna (nonce: $nonce) started with timeout $timeout"
    while oneinstance $0 $nonce
    do
        if (( $(lastunlock-get) < 60 )) ; then
            #: Now using [[id:597345ed-90e6-491b-9c70-43db87bc707d][@good lock_watcher.swift]] instead.
            # h-hook-unlock
        fi

        if (( $(idle-get) >= $timeout )) ; then
            #: We do this in [agfi:unlock-hook], too. The idle value doesn't seem to get updated when the laptop's lid is closed.
            reval-ecdate last-idle-reset
        fi

        if (( $(idle-get) >= $timeout || $(lastunlock-get) < 60 )) ; then
            edPre=$'\n' ecdate "$(color 255 100 255 "Deluna committed homicide! (idle: $(idle-get), last_unlock: $(lastunlock-get-min))")"
            ##
            lunaquit " via deluna" @STRUE
            kill-marker-luna-timer-late || true
            luna_skipped_set 0 @STRUE
            ##
            h-hook-deluna
            ##
        fi

        # sleep 3
        sleep 30
        #: to avoid cpu usage
    done
    ec deluna exited "(nonce: $nonce)"
}

function notnowluna {
    mdoc "DEPRECATED: Using lunaquit handles this usecase as well nowadays.
Not Now Luna!" MAGIC
    local vol="$(get-volume)"
    local timeout=150

    set-volume 0

    # No need for this much force:
    # local started="$(date +"%s")"
    # while (( ($(date +"%s") - $started) <= $timeout ))
    # do
    #     set-volume 0
    # done

    sleep $timeout

    set-volume "$vol"
}
##
bellj_socket=~/.sockets/bellj # @correct ensure-dir is called in `loop`

bellj_say="Jingle bells, jingle bells,
Jingle all the way.
Oh! what fun it is to ride
In a one-horse open sleigh."

function bell-jingles() {
    tts-glados1-cached $bellj_say
    # tts-gateway-i2 $bellj_say
}
##
function bell-ReichPhase() {
    @opts v 130 @ hearinvisible $NIGHTDIR/resources/audio/ReichPhase.wav
}
function bell-helicopter() {
    local duration="${1:-3}"

    trapexits
    {
        (
            ot-play-helicopter # it'd be better if this supported a duration itself, as ot-stop will stop everything.
            sleep "$duration"
        )
    } always {
        ot-stop
        trapexits-release
    }
}

function bell-diwhite {
    ot-play-diwhite "${1:-1}" "${@[2,-1]}"
}
##
function bell-repeat() {
    isSSH && {
        ecerr "$0: You're on SSH."
        return 1
    }
    local bell="${1:-bell-ReichPhase}"

    local bell_awaysh=no
    lo_sig2cancel=y lo_s=0.2 lo_p=${lo_p:-$bellj_socket} loop "$bell"
}
aliasfn bell-repeat-stop retry_sleep=0.1 retry-limited 500 loop-startover $bellj_socket
##
#: Messages waiting to be escalated to Telegram, shared by every bell-auto on this
#: machine. A single watcher drains the whole queue, so a bell that gets replaced
#: before its own escalation fires still gets its message delivered.
typeset -g bell_notif_queue_key='bell_notif_pending'
typeset -g bell_notif_since_key='bell_notif_since'

function h-bell-notif-enqueue {
    : "queues <msg> for the Telegram escalation, tagged with [group]

Entries are stored as '<group>TAB<msg>' so that [agfi:h-bell-notif-remove] can take
back one session's line once that session has been answered; an empty group is a
leading tab. [agfi:h-bell-tlg-render] strips the tag again."
    ##
    local msg="${1}" group="${2}"
    test -z "$msg" && return 1

    silent redism rpush "$bell_notif_queue_key" "${group}"$'\t'"${msg}" || return 1
    #: setnx, so the anchor stays on the OLDEST unsent message.
    silent redism setnx "$bell_notif_since_key" "$EPOCHSECONDS" || true
}

function h-bell-notif-since {
    : "epoch seconds at which the oldest unsent message was queued"
    redism get "$bell_notif_since_key"
}

function h-bell-notif-drain {
    : "outputs every queued entry, oldest first and still tagged, and empties the queue"
    #: The tags travel on into the sent batch's record, which is what lets an
    #: answer take its line back after sending ([agfi:h-bell-tlg-retract]).
    local out
    out="$(redism lrange "$bell_notif_queue_key" 0 -1)" || return 1

    h-bell-notif-clear

    ec "$out"
}

function h-bell-notif-remove {
    : "drops every queued message tagged with <group>; see [agfi:h-bell-notif-enqueue]"
    ##
    local group="${1}"
    test -n "$group" || return 1

    h-bell-list-remove-group "$bell_notif_queue_key" "$group" @RET

    #: With the queue empty, the anchor must go too, so the next message
    #: re-anchors the deadline on itself rather than on a line that was taken back.
    if (( $(redism llen "$bell_notif_queue_key" 2>/dev/null || ec 0) == 0 )) ; then
        h-bell-notif-clear
    fi
}

function h-bell-notif-clear {
    silent redism del "$bell_notif_queue_key" "$bell_notif_since_key" || true
}
aliasfn bell-notif-pending redism lrange bell_notif_pending 0 -1

function h-bell-list-remove-group {
    : "usage: h-bell-list-remove-group <key> <group>; drops the entries tagged <group> from the redis list <key>"
    local key="${1}" group="${2}"
    test -n "$key" && test -n "$group" || return 1

    local out
    out="$(redism lrange "$key" 0 -1)" || return 1
    test -n "$out" || return 0

    local entry
    for entry in "${(@f)out}" ; do
        #: An entry without a tab predates tagging and belongs to nobody.
        if [[ "$entry" == *$'\t'* && "${entry%%$'\t'*}" == "$group" ]] ; then
            #: count 0: every copy of this exact entry, not just the first.
            silent redism lrem "$key" 0 "$entry" || true
        fi
    done
}
##
#: Telegram batches that went out, kept so that answering a session can take its
#: line back afterwards: edited out while other lines remain, and the message
#: deleted with the last one. Per batch, `<prefix>:<batch>:lines' holds the tagged
#: entries still pending and `<prefix>:<batch>:meta' a hash of dest, host, the sent
#: message ids and the text last shown; `<group prefix>:<group>' is the set of
#: batches holding a line of that group. See ./docs/bell-auto.md.
typeset -g bell_tlg_batch_key_prefix='bell_tlg_batch'
typeset -g bell_tlg_group_key_prefix='bell_tlg_group'

function h-bell-tlg-render {
    : "usage: h-bell-tlg-render <host> <tagged-entry>...; the Telegram text for these entries, empty for none"
    local host="${1}"
    local -a lines=( "${@[2,-1]}" )
    #: Everything up to the first tab is the tag. Entries queued before tagging
    #: existed have no tab and pass through whole.
    lines=( "${(@)lines#*$'\t'}" )
    lines=( "${(@)lines:#}" )
    (( ${#lines} )) || return 0

    lines=( "${(@u)lines}" )  #: the same message from five sessions is still one line
    ec "${(F)lines}"$'\n'"(${host})"
}

function h-bell-tlg-batch-render {
    : "the current Telegram text of sent batch <batch>, empty once every line is answered"
    local batch="${1}"
    local key="${bell_tlg_batch_key_prefix}:${batch}"

    local out host
    out="$(redism lrange "${key}:lines" 0 -1)" || return 1
    test -n "$out" || return 0
    host="$(redism hget "${key}:meta" host)" || host=''

    h-bell-tlg-render "$host" "${(@f)out}"
}

function h-bell-tlg-batch-new {
    : "usage: h-bell-tlg-batch-new <dest> <host> <tagged-entry>...; records a batch about to be sent, and outputs its id"
    #: A week: past 48 hours Telegram refuses a bot's delete, but the tombstone edit
    #: in [agfi:h-bell-tlg-batch-retire] still works, so a late answer can settle it.
    local keep_t="${bell_auto_tlg_retract_t:-604800}"
    local dest="${1}" host="${2}"
    local -a entries=( "${@[3,-1]}" )
    test -n "$dest" && (( ${#entries} )) || return 1

    local batch="${EPOCHSECONDS}-${RANDOM}${RANDOM}"
    local key="${bell_tlg_batch_key_prefix}:${batch}"

    silent redism rpush "${key}:lines" "${entries[@]}" @RET
    silent redism hset "${key}:meta" dest "$dest" host "$host" @RET
    silent redism expire "${key}:lines" "$keep_t" || true
    silent redism expire "${key}:meta" "$keep_t" || true

    local group gkey
    for group in "${(@u)${(@)${(@M)entries:#*$'\t'*}%%$'\t'*}:#}" ; do
        gkey="${bell_tlg_group_key_prefix}:${group}"
        silent redism sadd "$gkey" "$batch" || true
        silent redism expire "$gkey" "$keep_t" || true
    done

    ec "$batch"
}

function h-bell-tlg-batch-forget {
    : "usage: h-bell-tlg-batch-forget <batch>; drops the record of a batch that has nothing left to retract"
    local batch="${1}"
    local key="${bell_tlg_batch_key_prefix}:${batch}"

    local out group
    out="$(redism lrange "${key}:lines" 0 -1)" || out=''
    for group in "${(@u)${(@)${(@M)${(@f)out}:#*$'\t'*}%%$'\t'*}:#}" ; do
        silent redism srem "${bell_tlg_group_key_prefix}:${group}" "$batch" || true
    done
    silent redism del "${key}:lines" "${key}:meta" || true
}

function h-bell-tlg-send {
    : "usage: h-bell-tlg-send <dest> <tagged-entry>...; sends the entries as one Telegram batch, kept for retraction"
    local dest="${1}"
    local -a entries=( "${@[2,-1]}" )

    local host
    host="$(hostname)"

    #: Recorded before sending, so an answer that lands mid-send is not lost: it
    #: takes its line out of the record, and the reconcile below catches up.
    local batch text
    batch="$(h-bell-tlg-batch-new "$dest" "$host" "${entries[@]}")" || batch=''
    if test -n "$batch" ; then
        text="$(h-bell-tlg-batch-render "$batch")" || text=''
        if test -z "$text" ; then
            h-bell-tlg-batch-forget "$batch"
            return 0
        fi
    else
        ecgray "$0: could not record the batch; it will not be retractable."
        text="$(h-bell-tlg-render "$host" "${entries[@]}")"
        test -n "$text" || return 0
    fi

    local -a text_lines=( "${(@f)text}" )
    #: The last line is the host.
    ec "$0: escalating $(( ${#text_lines} - 1 )) message(s) to Telegram."

    #: Time-bounded because this must never be the thing that hangs, no matter how
    #: [agfi:tsend] behaves. `reval-timeout' rather than `gtimeout', since tnotif is a
    #: zsh function and an external timeout binary cannot run one.
    local tnotif_opts=( --print-ids )
    local out
    if ! out="$(tlg_notifs="$dest" reval-timeout 60 tnotif "$text")" ; then
        ecgray "$0: the Telegram escalation failed."
        test -n "$batch" && h-bell-tlg-batch-forget "$batch"
        return 1
    fi
    test -n "$batch" || return 0

    #: Unquoted, so that no output is no ids rather than one empty one.
    local -a ids=( ${(M)${(f)out}:#[[:digit:]]##} )
    if (( ${#ids} == 0 )) ; then
        h-bell-tlg-batch-forget "$batch"
        return 0
    fi

    local key="${bell_tlg_batch_key_prefix}:${batch}"
    silent redism hset "${key}:meta" ids "${(j: :)ids}" shown "$text" @RET
    h-bell-tlg-reconcile "$batch"
}

function h-bell-tlg-reconcile {
    : "brings sent batch <batch> in line with its remaining lines: edits them in, or deletes it once none are left"
    local batch="${1}"
    local key="${bell_tlg_batch_key_prefix}:${batch}"

    local dest ids
    dest="$(redism hget "${key}:meta" dest)" || return 1
    ids="$(redism hget "${key}:meta" ids)" || return 1
    #: No ids yet means the sender is still sending and reconciles after; no dest
    #: means the batch was already retired or has expired.
    test -n "$dest" && test -n "$ids" || return 0
    local -a id_list=( ${(s: :)ids} )

    #: Re-render after every edit: two answers racing can each edit with a text the
    #: other has since outdated, and the last one to finish must see the final state.
    #: Bounded, since each round is a network call.
    local text shown i
    for i in {1..5} ; do
        text="$(h-bell-tlg-batch-render "$batch")" || return 1
        if test -z "$text" ; then
            h-bell-tlg-batch-retire "$batch" "$dest" "${id_list[@]}"
            return $?
        fi

        shown="$(redism hget "${key}:meta" shown)" || return 1
        [[ "$text" == "$shown" ]] && return 0

        #: A batch too long for one message went out in chunks; it still gets
        #: deleted at the end, but is not worth re-flowing across them meanwhile.
        (( ${#id_list} == 1 )) || return 0

        reval-timeout 60 tsend edit --parse-mode markdown -- "$dest" "${id_list[1]}" "$text" @RET
        silent redism hset "${key}:meta" shown "$text" @RET
    done
}

function h-bell-tlg-batch-retire {
    : "usage: h-bell-tlg-batch-retire <batch> <dest> <id>...; deletes a fully answered batch's message"
    local batch="${1}" dest="${2}"
    local -a ids=( "${@[3,-1]}" )
    local key="${bell_tlg_batch_key_prefix}:${batch}"

    #: DEL answers 1 to exactly one caller, so racing answers delete once.
    local claimed
    claimed="$(redism del "${key}:meta")" || return 1
    (( claimed == 1 )) || return 0
    silent redism del "${key}:lines" || true

    #: Bots cannot delete a message older than 48 hours, even as admins, but can
    #: edit their own at any age. So [agfi:tsend-retract] marks it settled rather
    #: than leave it looking pending. See ./docs/bell-auto.md.
    tsend-retract "$dest" "✓ answered" "${ids[@]}"
}

function h-bell-tlg-retract {
    : "takes <group>'s lines back out of every sent Telegram batch; see [agfi:h-bell-agent-ack]"
    local group="${1}"
    test -n "$group" || return 1

    local gkey="${bell_tlg_group_key_prefix}:${group}"
    local out
    out="$(redism smembers "$gkey")" || return 1
    test -n "$out" || return 0

    local batch
    for batch in "${(@f)out}" ; do
        h-bell-list-remove-group "${bell_tlg_batch_key_prefix}:${batch}:lines" "$group" || continue
        #: SREM per batch rather than DEL of the set: a batch sent while we work
        #: here joins the set, and must stay for the next answer.
        silent redism srem "$gkey" "$batch" || true
        h-bell-tlg-reconcile "$batch" ||
            ecgray "$0: could not update the Telegram batch ${batch}."
    done
}
##
function h-bell-auto-notify {
    : "stages 2-4 of the escalation ladder; see [agfi:bell-auto] and ./docs/bell-auto.md

Stage 2 posts a desktop notification, stage 3 quietly watches for the user coming
back, and stage 4 escalates to Telegram if they never do."
    ##
    #: A channel used for nothing else. Hosts without one keep the general channel.
    local tlg_dest="${bell_auto_tlg_dest:-${tlg_logger_notif:-${tlg_notifs}}}"
    local msg="${1}"
    local desktop_title="${bell_auto_notif_title:-}" desktop_subtitle="${bell_auto_notif_subtitle:-}"
    local desktop_body="${bell_auto_notif_body-$msg}"

    #: Notifications are opt-in per call site: without a message there is nothing
    #: worth saying, and this is what keeps `stop_mode=auto` safe for every existing
    #: caller (e.g. [agfi:bella-zsh] already pops its own `alert "Completed: ..."`).
    test -z "$msg" && return 0

    #: Stage 2. Desktop only; Telegram is stage 4, deliberately later.
    notif_tlg=n notif_title="$desktop_title" notif_subtitle="$desktop_subtitle" notif_body="$desktop_body" \
        notif_ignore_dnd_p="${notif_ignore_dnd_p:-n}" notif "$msg"

    if bool "${bell_auto_notif_alert:-n}" ; then
        #: Off by default: an [agfi:hs-alert] overlay is drawn outside the notification
        #: system, so it survives Do Not Disturb. Enable only when that bypass is
        #: explicitly wanted, with `bell_auto_notif_alert=y`.
        #:
        #: Bounded and silenced: a wedged Hammerspoon otherwise blocks here for the
        #: 30s baked into [agfi:hammerspoon] and dumps a stacktrace, which is a silly
        #: way for a notification to fail.
        silence reval-timeout 10 @opts dur "${bell_auto_alert_dur:-10}" @ alert "$msg" ||
            ecgray "$0: hs-alert failed; is Hammerspoon responsive?"
    fi

    local tlg="${bell_auto_tlg:-auto}"
    if [[ "$tlg" == auto ]] ; then
        #: At the office the laptop is often left behind, so the phone is the only
        #: channel that can still reach us. At home we carry the machine with us.
        if office-p ; then
            tlg=y
        else
            tlg=n
        fi
    fi
    bool "$tlg" || return 0

    #: Tagged with the caller's `bell_auto_notif_group' so that answering the
    #: session takes its line back before the batch goes out
    #: ([agfi:h-bell-agent-ack]). Empty for callers that have no such fact.
    h-bell-notif-enqueue "$msg" "${bell_auto_notif_group}" || return 0

    #: Stage 3. Silent watch: did they come back after we gave up ringing?
    #:
    #: The watcher takes its OWN nonce rather than sharing bell-auto's. Otherwise any
    #: unrelated bell cancels a pending escalation: [agfi:bella-zsh] fires on every
    #: completed command and the sc bells run with stop_mode=idle, and neither carries
    #: a message, so they would take the nonce and then never drain the queue --
    #: stranding the message in redis with nobody watching it.
    local nonce
    nonce="$(oneinstance-setup bell-auto-notify)" || return 1

    local idle_t="${bell_auto_t:-30}"

    #: Anchored to the OLDEST unsent message, so a steady drip of bells cannot
    #: postpone the batch forever.
    local since
    since="$(h-bell-notif-since)" || since=''
    test -n "$since" || since="$EPOCHSECONDS"
    local deadline=$(( since + ${bell_auto_tlg_t:-900} ))

    while oneinstance bell-auto-notify "$nonce"
    do
        if (( $(idle-get) <= idle_t )) ; then
            ecgray "$0: user came back; dropping the Telegram escalation."
            h-bell-notif-clear
            return 0
        fi

        (( EPOCHSECONDS >= deadline )) && break
        sleep "${bell_auto_tlg_poll:-30}"
    done

    #: Bail out if we left the loop because a newer watcher took over; it owns the
    #: queue now and will send everything, ours included.
    oneinstance bell-auto-notify "$nonce" || return 0

    #: Stage 4. Everything queued goes out together, including messages from sessions
    #: whose own bell was long since replaced.
    local pending
    pending="$(h-bell-notif-drain)" || return 0
    test -n "$pending" && ! isSpace "$pending" || return 0

    tlg-dest-assert "$tlg_dest" bell_auto_tlg_dest @RET
    h-bell-tlg-send "$tlg_dest" "${(@f)pending}"
}

function bell-auto {
    : "rings <engine> until the user comes back, then escalates; see ./docs/bell-auto.md

bell_auto_stop_mode: idle | idle+timeout | notif | bell+notif | auto (default) | auto-once

auto-once resolves like auto, except that it never loops: where auto would
ring until the user comes back, it rings once and notifies."
    ##
    if ! isLocal ; then
        ecerr "$0: You're not on a local machine."
        return 1
    fi

    #: You might need to use `sleep $timeout ; ...` to test bell-auto.

    bella_zsh_disable1
    local bell_awaysh=no

    local engine=( "${@:-bello}" )
    local timeout="${bell_auto_t:-30}"  #: The timeout should perhaps be bigger than sleep+engine, otherwise activity can get ignored.
    local sleep="${bell_auto_sleep:-${bell_auto_st:-0}}"  #: The lower, the more CPU usage in single mode.
    local single="${bell_auto_single:-${bell_auto_sm}}"
    local skipfirst="${bell_skip_first:-${bell_auto_sf}}"
    local exit_cmd=("${(@)bell_auto_exit}")
    local stop_mode="${bell_auto_stop_mode:-auto}"
    local max_t="${bell_auto_max_t:-3600}"  #: Wall-clock cap on ringing. Named max_t because bell_auto_t is already the idle threshold.
    local notif_msg="${bell_auto_notif_msg}"

    if [[ "$stop_mode" == (auto|auto-once) ]] ; then
        #: The ringing loop earns its keep in exactly one situation: open speakers
        #: in a private space, where repetition reaches a person the first ring
        #: missed. Everything else defeats it --
        #:
        #: - In a meeting, even one ring is wrong: speakers feed it into the mic,
        #:   headphones play it over whoever is talking. Notification only.
        #:   [agfi:meeting-p] checks all tabs in running scriptable browsers,
        #:   including background tabs and browsers other than the default.
        #: - On speakers at the office or during quiet hours, others hear every repeat.
        #: - On headphones, ring once: if they are on your ears the first ring did
        #:   the job and the loop would just keep ducking your audio; if they are
        #:   on the desk, nobody hears any number of rings and looping would only
        #:   delay the notification ladder by up to max_t.
        #: - auto-once opts out of the loop altogether, for callers whose user
        #:   finds the bell anyway (the agent hooks, [agfi:h-bell-agent-hook]).
        local requested="$stop_mode"
        if meeting-p ; then
            stop_mode='notif'
        elif [[ "$requested" == auto-once ]] || quiet-public-audio-p || headphones-p ; then
            stop_mode='bell+notif'
        else
            stop_mode='idle+timeout'
        fi

        ecgray "$0: stop_mode=${requested} resolved to ${stop_mode}."
    fi

    case "$stop_mode" in
        idle|idle+timeout|notif|bell+notif) ;;
        *)
            ectrace "$0: unknown stop_mode: ${stop_mode}"
            return 1
            ;;
    esac

    #: Headphones are a playback limit, including explicit repeating modes.
    #: Continuous engines need their exit/cleanup path and are handled below.
    if test -z "$exit_cmd[*]" && [[ "$stop_mode" == (idle|idle+timeout) ]] && headphones-p ; then
        stop_mode='bell+notif'
        ecgray "$0: headphones limit this bell to one ring."
    fi

    if test -n "$exit_cmd[*]" && [[ "$stop_mode" == (notif|bell+notif) ]] ; then
        #: Those modes do not loop, so an exit command would never run. The sc bells
        #: ([agfi:bell-auto-sc]) rely on it to stop a *continuous* sound, which would
        #: otherwise play forever.
        ecgray "$0: bell_auto_exit is set; downgrading ${stop_mode} to idle+timeout."
        stop_mode='idle+timeout'
    fi

    local nonce
    nonce="$(oneinstance-setup bell-auto)" || return 1

    ec "$0 (nonce: $nonce) started with stop_mode $stop_mode, timeout $timeout and engine: $engine[@]"

    if [[ "$stop_mode" == (notif|bell+notif) ]] ; then
        #: `skipfirst` means the user is already looking at the terminal
        #: (see [agfi:bella-zsh-maybe]), so do not bother them at all.
        if test -n "$skipfirst" ; then
            ec "$0 exited without ringing (skipfirst). (nonce: $nonce)"
            return 0
        fi

        if [[ "$stop_mode" == 'bell+notif' ]] ; then
            reval "$engine[@]"
        fi

        h-bell-auto-notify "$notif_msg"
        ec "$0 exited. (nonce: $nonce)"
        return 0
    fi

    local started="$EPOCHSECONDS"
    local capped=''

    if test -z "$skipfirst" ; then
        reval "$engine[@]"
        sleep "$sleep"
        #: necessary for succesfully exiting sc bells because they take time to initialize. It also makes it act as a onetime bell in case of an active user.
    fi

    while oneinstance $0 $nonce
    do
        if (( $(idle-get) <= $timeout )) ; then
            ec "$0 exited because of user activity."
            break
        fi

        if [[ "$stop_mode" == 'idle+timeout' ]] && (( (EPOCHSECONDS - started) >= max_t )) ; then
            #: They are clearly not coming back for the sound. Stop making noise and
            #: leave something behind that they will find later.
            ec "$0 stopped ringing after ${max_t}s; falling back to a notification."
            capped=y
            break
        fi

        #: A loop started on speakers must also stop when headphones connect.
        if test -z "$exit_cmd[*]" && headphones-p ; then
            ecgray "$0: headphones connected; stopping repeats and notifying."
            capped=y
            break
        fi

        if test -z "$single" ; then #: it's better that we we play first and then sleep
            reval "$engine[@]"
        fi

        #: @optional We can repeat the checks here, to exit more aggressively
        sleep "$sleep"
    done
    test -n "$exit_cmd[*]" && reval-ec "$exit_cmd[@]"

    if test -n "$capped" ; then
        h-bell-auto-notify "$notif_msg"
    fi

    ec "$0 exited. (nonce: $nonce)"
}
function bell-auto-stop {
    : "forces active bell-autos to exit, and cancels any pending Telegram escalation"
    #: Both nonces, because the escalation watcher deliberately has its own; and the
    #: queue too, since 'be quiet' should not resurface later as a phone notification.
    silent oneinstance-setup bell-auto
    silent oneinstance-setup bell-auto-notify
    h-bell-notif-clear
}
aliasfn bellaok bell-auto-stop
##
aliasfn bellsc-stop ot-stop
##
aliasfn bellsc-heli ot-play-helicopter
#: `stop_mode idle` is pinned because the engine starts a *continuous* sound and the
#: loop exists solely to run bellsc-stop afterwards.
aliasfn bell-auto-sc @opts single y sleep 1 t 1.3 stop_mode idle exit bellsc-stop @ bell-auto
aliasfn bella-heli bell-auto-sc bellsc-heli
aliasfn bella-diwhite bell-auto-sc bell-diwhite 9999999 # 9999999/3600/24 = 115.74072916666667
aliasfn bellr-toy bell-repeat bell-toy
aliasfn bellr-gc bell-repeat bell-greencase
aliasfn bella-toy bell-auto bell-toy
aliasfn bella-gc bell-auto bell-greencase
##
aliasfn bella bella-toy
aliasfn bellj bella
aliasfn okj bell-auto-stop

#: main gateway of a single alarm bell
# aliasfn bello awaysh bell-diwhite
aliasfn bello awaysh bell-ReichPhase
##
function bella_zsh_disable1 {
    if (( $#@ == 0 )) ; then
        typeset -g bella_zsh_disable1=y
    else
        bella_zsh_disable1=y reval "$@"
    fi
}

function bell-zsh-start {
    if ai-agent-p ; then
        #: Skip the startup bell for shells spawned by AI agents (Claude Code, Codex, ...) — they start many shells.
        #: Returning before the log, too: agent shells would otherwise swamp it.
        return 0
    fi

    #: A shell nobody is looking at must not ring. [agfi:human-interactive-p]
    #: is the gate; a skipped shell is still logged, since those are rare and
    #: the log is what makes the next stray bell diagnosable.
    local skip=''
    human-interactive-p || skip='not human-interactive'

    #: Log starting script and invocation if the directory is usable.
    local log_dir="${HOME}/logs"
    {
        if [[ -d "${log_dir}" ]] || ( umask 077; command mkdir -p -- "${log_dir}" ) ; then
            {
                ec $'\n'"--- $(now) "
                print -r -- "zsh:    $(ps -ww -o command= -p $$)"
                print -r -- "parent: $(ps -ww -o command= -p $PPID)"
                [[ -n $ZSH_EXECUTION_STRING ]] &&
                    print -r -- "exec:   ${(q)ZSH_EXECUTION_STRING}"
                [[ -n $skip ]] &&
                    print -r -- "skip:   $skip"
            } >> "${log_dir}/bell-zsh-start"
        fi
    } 2>/dev/null || true

    if test -n "$skip" ; then
        return 0
    fi

    bell-lm-mhm "$@"
}

function bell-zsh1 {
    @opts v 70 @ hearinvisible "$(rndarr $NIGHTDIR/resources/audio/zsh1/$~audioglob)"
}
# aliasfn bell-zsh bell-zsh1
function bell-zsh {
     local cmd head=''
        if cmd=($(hist-last)) ; then
            @opts dur 2 @ alert "Completed: $cmd"
            ##
            head="$(sout fnrep which 'print -r "$@" >&1 >&2' whichm "$cmd[1]" |& gtail -n 1)"
            if [[ "$head" =~ '^.*=\S*\s*(\S*)' ]] ; then
                head="${match[1]}"
            fi
            if test -z "$(ec "$head" | sd '\W' '')" ; then
                head="$cmd[1]"
            fi
            if test -n "$head" ; then
                local msg="Completed: $head"
                dact var-show msg

                if isDarwin ; then
                    # bell_awaysh=no redo2 2 tts-say-i1 $msg
                    ##
                    local fsay_v fsay_r
                    fsay_r=140
                    ##
                    #: @bad
                    # fsay_v=Bubbles
                    # fsay_v=Boing
                    ##
                    # fsay_v=Sandy
                    # fsay_v=Trinoids
                    # fsay_v=Zarvox
                    # fsay_v=Whisper
                    fsay_v=Cellos
                    # fsay_v='Good News'
                    # fsay_v=Organ
                    # bell_awaysh=no redo2 2 fsay $msg
                    fsay "$msg, $msg"
                fi
            fi
        fi
}
aliasfn bella-zsh bell-auto bell-zsh
@opts-setprefix bella-zsh bell-auto
# aliasfn bellz bella-zsh # just use bellj?
## https://www.iterm2.com/triggers.html
# We might need to use `reset` after these magic commands, as they cause more than once activation in certain situations (tmux, mosh, emacs, etc)(Because the redraw the screen): https://iterm2-discuss.narkive.com/BQCgkSxC/trigger-only-in-new-output
# If this is a big issue, add a UID to the magic commands, and store them in redis. Don't run commands for duplicate IDs. Periodically clean the stored IDs to minimize conflict chance.
aliasfnq bella-magic ec $'\n'"${ITERMMAGIC}_BELLA" # slow activation is due to iTerm. The bell 'rings' almost immediately once it reaches BrishGarden.

function bella-zsh-magic {
    test -z "$ITERM_SESSION_ID" && return 1
    ec $'\n'"${ITERMMAGIC}_ZSH_BELLA_${ITERM_SESSION_ID}"
}

function bella-zsh-gateway {
    if { isGuest && ! isGrayfur } || bool "$bella_zsh_disable1" || test -z "$HISTFILE" ; then
        # bella-zsh is a tad opinionated, so I am disabling it for guests.

        return 0
    fi

    if isSSH ; then
        # bella-zsh-magic
    elif terminal-supported-p ; then
        bella-zsh-maybe
    fi
}

function bella-zsh-maybe {
    # @notcrossplatform
    # this is called via BrishGarden by iTerm

    if isDarwin ; then
        local ITERM_SESSION_ID="${1:-$ITERM_SESSION_ID}" # brishz has its own bogus ITERM_SESSION_ID, so prefer explicit input

        # https://github.com/marzocchi/zsh-notify does essentially the same thing as us, so we can copy it to support Linux and Apple Terminal.
        if terminal-session-is-focused ; then
            local skipfirst=''
            terminal-is-focused && skipfirst=y
            silent awaysh @opts sf "$skipfirst" t 60 @ bella-zsh
        else
            # Do not use bell-auto for inactive sessions
            awaysh bell-zsh
        fi
    fi
}
##
aliasfn bell-dl tts-glados1-cached 'Download, complete'
##
function bell-enabled-p {
    typeset -g bell_enabled_p

    if test -n "$bell_enabled_p" ; then
        bool "$bell_enabled_p"
        return $?
    else
        if h-bell-enabled-p; then
            bell_enabled_p=y
            return 0
        else
            bell_enabled_p=n
            return 1
        fi
    fi
}

function h-bell-enabled-p {
    if isMBP || isMB2 ; then
        return 0
    fi

    if isServer || ! test -d "$GREENCASE_DIR" ; then
        return 1
    else
        return 0
    fi
}

function bell-maker {
    #: @warning This function gets called a lot, so do not create subshells in it.
    ##
    local name="${1}" fs=( ${@[2,-1]} )

    local fn="bell-$name"
    if (( ${#fs} == 0 )) || ! bell-enabled-p ; then
        fndef $fn true
    else
        assert-args name fs @RET
        local i
        for i in {1..${#fs}} ; do
            local f="${fs[$i]}"
            ##: This is too expensive:
            # if ! test -e "$f" ; then
            #     fs[$i]="$GREENCASE_DIR/$f"
            # fi
            # fs[$i]="$(grealpath -- "${fs[i]}")"
            ##
            if [[ "$f" != /* ]] ; then
                fs[$i]="$GREENCASE_DIR/$f"
            fi
            ##
        done

        local marker
        marker="BELL_${${name:u}//-/_}_MARKER"
        # marker="BELL_${name:u}_MARKER"

        fndef $fn bell-ringer "$marker" "$fs[@]"
    fi
}

function bell-ringer {
    local marker="${1}" fs=("${@[2,-1]}") awaysh="${bell_awaysh:-y}"
    assert-args marker fs

    bella_zsh_disable1
    if @opts p [ redo loop ] r y xp [ bell- tts- ] @ fn-isTop ; then
        if test -z "$bell_awaysh" ; then
            ecgray "$0: parent 'redo' (etc) detected; Switching awaysh off."
            awaysh="no"
        fi
    fi
    if bool "$awaysh" ; then
        awaysh-bnamed "$marker" @opts loudidle y @ hear-rnd "$fs[@]"
    else
        hear_loudidle="${hear_loudidle:-y}" hear-rnd "$fs[@]"
    fi
}
## Little Misfortune
function bell-lm-maker {
    local name="${1}" fs=("${@[2,-1]}")

    if (( ${#fs} == 0 )) || ! bell-enabled-p ; then
        fndef "bell-lm-$name" true
    else
        assert-args name fs @RET

        local i
        for i in {1..${#fs}} ; do
            local f="${fs[$i]}"
            if [[ "$f" != /* ]] ; then
                fs[$i]="$GREENCASE_DIR/LittleMisfortune/$f"
            fi
        done

        bell-maker "lm-$name" "$fs[@]"
    fi
}

function bell-lm-maker-dir {
    local name="${1}" f="${2}"

    if isServer || ! test -e "$GREENCASE_DIR" ; then
        fndef "bell-lm-$name" true
    else
        assert-args name f @RET

        bell-lm-maker "$name" $GREENCASE_DIR/LittleMisfortune/$f/${~audioglob}
    fi
}

typeset -ga bell_lm_MI_files=()
function bell-lm-MI {
    if (( ${#bell_lm_MI_files} == 0 )) ; then
        typeset -ga bell_lm_MI_files=("${GREENCASE_DIR}"/LittleMisfortune/flac/*MI*.flac(.DN))
    fi
    bell-ringer $bell_lm_MI_files{@}
}

bell-lm-maker diary-search-fx 'flac/BenjaminDiarySearch.flac'
bell-lm-maker lets-finish-this 'flac/25_40_MI_letsfinishthis.flac'
#: @duplicateCode/ea5695ff25d1167de95f305e71f8aa52: Hammerspoon plays this
#: file itself as its load bell, in hammerspoon/core/reload.lua.
bell-lm-maker eternalhappiness 01_09_MI_eternalhappiness.flac
bell-lm-maker whattimeisit 20_02_MI_whattimeisit.flac
bell-lm-maker timetoparty flac/08_06_MI_timetocheckouttheparty..blue..flac
bell-lm-maker strawberryjuice flac/10.3_09_MI_strawberryjuice..blue..flac
bell-lm-maker amiindanger flac/06.4_04_MI_amiindanger.flac
bell-lm-maker shouldisitdown flac/16-1_15_MI_shouldisitdown.flac
bell-maker lm-fail LittleMisfortune/flac/10.4_27_MI_fail1..blue..flac
aliasfn bell-fail bell-lm-fail
##
# bell-lm-maker-dir mhm mhm
function bell-lm-mhm {
	bell-ringer "BELL_LM_MHM_MARKER" "$GREENCASE_DIR/LittleMisfortune/mhm/16_31_MI_mhm..blue..flac" "$GREENCASE_DIR/LittleMisfortune/mhm/16_36_MI_mmhm..blue..flac" "$GREENCASE_DIR/LittleMisfortune/mhm/17.2_08_MI_mmhmm..blue..flac" "$GREENCASE_DIR/LittleMisfortune/mhm/18_09_MI_mmhmm..blue..flac"
}

function bell-lm-ok {
    local files=(
        ${GREENCASE_DIR}/LittleMisfortune/flac/11_34_MI_ok.flac
        ${GREENCASE_DIR}/LittleMisfortune/flac/07_14_MI_ok.flac
        ${GREENCASE_DIR}/LittleMisfortune/flac/11_16_MI_ok.flac
        ${GREENCASE_DIR}/LittleMisfortune/flac/09_17_MI_ok.flac
        ${GREENCASE_DIR}/LittleMisfortune/flac/29_07_MI_ok.flac
        ${GREENCASE_DIR}/LittleMisfortune/flac/17_64_MI_ok.flac
        ${GREENCASE_DIR}/LittleMisfortune/flac/18.6_14_MI_ok.flac
        ${GREENCASE_DIR}/LittleMisfortune/flac/16_54_MI_laughok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/17.3_17_MI_okok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/10_03_MI_okokok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/16.4_03_MI_okgreat.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/18.6_38_MI_okokagain.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/DanceDance_crowd_cheer_OK.flac
        ${GREENCASE_DIR}/LittleMisfortune/flac/17_25_MI_mok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/16_28_MI_ahok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/17_36_MI_ahok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/16_13_MI_ahok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/17_58_MI_ahok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/08_14_MI_ahok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/09_21_MI_ahok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/22_13_MI_hmmok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/17_31_MI_mmmok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/10_11_MI_mmmok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/18_13_MI_mmmok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/10.2_36_MI_ahok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/18.6_19_MI_ahok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/10.2_37_MI_mook.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/16-1_07_MI_ahok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/16-1_32_MI_oyok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/18.6_72_MI_ahok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/18.6_43_MI_ahok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/10.3_15_MI_mmmok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/06.2_06_MI_mmmok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/18.6_67_MI_huhok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/17.3_21_MI_mmmok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/18.1_34_MI_huhok.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/13_03_MI_ahoknice.flac
        # ${GREENCASE_DIR}/LittleMisfortune/flac/10.2_12_MI_nommmok.flac
    )

    bell-ringer "BELL_LM_OK_MARKER" "${files[@]}"
}
##
bell-lm-maker mo-very-wrong flac/20_02_MO_verywrong.flac
bell-lm-maker mo-sth-wrong-here flac/20_01_MO_somethingwronghere.flac
bell-lm-maker mo-no-right-or-wrong flac/04_09_MO_thereisnorightorwrong.flac

bell-lm-maker mo-welldone flac/17.1_11_MO_welldone.flac
# `fr heari 'flac/ MI cool'`
##
function reval-onhold {
    local id="$(uuidm)_REVAL_ONHOLD_MARKER"
    id="${id:u}"

    setopt localtraps
    trap "" INT
    {
        (
            ##
            # awaysh-bnamed "$id" @opts s 0 @ loop hearinvisible "$ONHOLD"
            #: Not `play': see [agfi:hear-sox] on sox's playback deadlock.
            awaysh-bnamed "$id" ffplay -nodisp -loglevel error -loop 0 "$ONHOLD"
            ##
            reval "$@"
        )
    } always {
        # @raceCondition it's possible to kill the parent shell before the player has spawned, and then the player can go on live forever. Since switching away from mpv, this problem should have become somewhat mitigated
        kill-marker $id
        awaysh-bnamed KILLER eval "sleep 1 && kill-marker $id"
    }
}
aliasfn kill-marker-onhold kill-marker REVAL_ONHOLD_MARKER
function reval-bell() {
    local bell=("${reval_bell_engine[@]:-${reval_bell_e[@]:-${reval_bell_bell[@]:-bello}}}")
    setopt localtraps
    trap "" INT
    {
        (
            reval "$@"
        )
    } always {
        bell_awaysh=n silent reval "$bell[@]" # bell_awaysh seems to not work when we use 'xl', idk why
    }
}
aliasfn reval-bell-lm-mhm @opts bell bell-lm-mhm @ reval-bell
## Pink Panther:
bell-maker pp-electricity1 "PlayStation - Pink Panther Pinkadelic Pursuit - Everything/AMB07_etincel..blue..wav"
bell-maker pp-electricity2 "PlayStation - Pink Panther Pinkadelic Pursuit - Everything/AMB11_etincel..blue..wav" # shorter
bell-pp-electricity() { do-rnd bell-pp-electricity{1..2} }
bell-maker pp-nok "PlayStation - Pink Panther Pinkadelic Pursuit - Everything/SOUND_00_nok..blue..wav"
bell-maker pp-ok "PlayStation - Pink Panther Pinkadelic Pursuit - Everything/SOUND_00_ok..blue..wav"
bell-maker pp-attack-rotational1 "PlayStation - Pink Panther Pinkadelic Pursuit - Everything/SOUND_p_attac..blue..wav"
bell-maker pp-attack-rotational2 "PlayStation - Pink Panther Pinkadelic Pursuit - Everything/SOUND_p_attac2..blue..wav"
bell-maker pp-attack-rotational3 "PlayStation - Pink Panther Pinkadelic Pursuit - Everything/SOUND_p_attac3..blue..wav"
bell-pp-attack-rotational() { do-rnd bell-pp-attack-rotational{1..3} }
bell-maker pp-piece1 "PlayStation - Pink Panther Pinkadelic Pursuit - Everything/SOUND_piece1..blue..wav"
bell-maker pp-piece2 "PlayStation - Pink Panther Pinkadelic Pursuit - Everything/SOUND_piece2..blue..wav"
bell-maker pp-piece3 "PlayStation - Pink Panther Pinkadelic Pursuit - Everything/SOUND_piece3..blue..wav"
bell-pp-piece() { do-rnd bell-pp-piece{1..3} }
bell-pp-piece-r() { redo2 10 bell-pp-piece }
### Toy Story:
bell-maker ts-to-infinity 'toy story movie/to_inf.wav'  #: low quality sound?

bell-maker ts-stage-clear 'Mobile - Toy Story Mania - Everything/Everything/mStageClear.wav'
bell-maker ts-mech-target 'Mobile - Toy Story Mania - Everything/Everything/rt_mechanicTargetEnd.wav'
bell-maker ts-magic-beep 'Mobile - Toy Story Mania - Everything/Everything/ling.wav'  #: too shrill
bell-maker ts-unlock-item 'Mobile - Toy Story Mania - Everything/Everything/mUnlockItem.wav'
bell-maker ts-unlock-item2 'Mobile - Toy Story Mania - Everything/Everything/mUnlockItem2.wav'
### Starcraft:
# @alt tts-gateway 'Garden, Online'
bell-maker sc2-nav_online "Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Adjutant/Adjutant/zCutscene_Zerg04_DropShipAdjutant_020_navigation online..blue...ogg"
aliasfn reval-bell-sc2-nav_online @opts bell bell-sc2-nav_online @ reval-bell
##

bell-maker sc2-connect 'Starcraft/Starcraft I Brood War/PC Computer - StarCraft Brood War - Interface/interface/connect1.wav'
bell-maker sc2-disconnect 'Starcraft/Starcraft I Brood War/PC Computer - StarCraft Brood War - Interface/interface/disconn1.wav'

bell-maker sc2-mousedown1 'Starcraft/Starcraft I Brood War/PC Computer - StarCraft Brood War - Interface/interface/mousedown1.wav'
# bell-maker sc2-mousedown2 'Starcraft/Starcraft I Brood War/PC Computer - StarCraft Brood War - Interface/interface/mousedown2.wav' #: almost the same as =sc2-mousedown1=
# bell-maker sc2-mouseover1 'Starcraft/Starcraft I Brood War/PC Computer - StarCraft Brood War - Interface/interface/mouseover1.wav'
# bell-maker sc2-mouseover2 'Starcraft/Starcraft I Brood War/PC Computer - StarCraft Brood War - Interface/interface/mouseover2.wav'

# bell-maker sc2-scorefill 'Starcraft/Starcraft I Brood War/PC Computer - StarCraft Brood War - Interface/interface/scorefill.wav'

bell-maker sc2-countdown-beep 'Starcraft/Starcraft I Brood War/PC Computer - StarCraft Brood War - Interface/interface/countdown.wav'

bell-maker sc2-activating-defense-turrets 'Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Adjutant/Adjutant/zMission_Lab01_DropShipAdjutant_067..activating automated defense turrets..blue..ogg'

bell-maker sc2-activate-warbot-shield 'Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Adjutant/Adjutant/zMission_Lab01_DropShipAdjutant_079..activate warbot shield..blue..ogg'

bell-maker sc2-activating_bots "Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Adjutant/Adjutant/zMission_Lab01_DropShipAdjutant_066_activating automated sentry bots..blue...ogg"
# aliasfn reval-bell-sc2-activating_bots @opts bell bell-sc2-activating_bots @ reval-bell

bell-maker sc2-eradicator_destroyed "Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Adjutant/Adjutant/zMission_Lab01_DropShipAdjutant_172_eradicator destroyed situation critical..blue...ogg"

bell-maker sc2-containment-breach 'Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Adjutant/Adjutant/zMission_Lab01_DropShipAdjutant_061..containment breach, zerg specimens free..blue..ogg'

bell-maker sc2-zerg-detected 'Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Adjutant/Adjutant/zScripted_ZAdjutantIntro_DropShipAdjutant_019_warning zerg organisms detected..blue..ogg'

bell-maker sc2-extreme-zerg-infestation 'Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Adjutant/Adjutant/zCutscene_Zerg04_DropShipAdjutant_014_warning destination contains extreme levels of zerg infestation, confirm..blue..ogg'

bell-maker sc2-personnel-must-evacuate 'Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Adjutant/Adjutant/zCutscene_Zerg02_DropShipAdjutant_016_all personal must evacuate..blue..ogg'

bell-maker sc2-no-more-personnel-remain 'Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Adjutant/Adjutant/zMission_Lab01_DropShipAdjutant_118..no more personnel remain on sublevel..blue..ogg'

bell-maker sc2-testing-repeating-instructions 'Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Adjutant/Adjutant/zMission_Lab01_DropShipAdjutant_150..testing, no playback errors detected, repeating instructions..blue..ogg'

bell-maker sc2-subject-unresponsive-translating 'Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Adjutant/Adjutant/zMission_Lab01_DropShipAdjutant_151..subject is unresponsive, translating isntructions into native language..blue..ogg'
##
bell-maker sc2-my-sins 'Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Zeratul/Zeratul/zSMAmbient_Zeratul_Zeratul_003_my sins weigh heavy..blue..ogg'

bell-maker sc2-will-face-justice 'Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Zeratul/Zeratul/zSMAmbient_Zeratul_Zeratul_004_I will face justice for my acts..blue..ogg'

bell-maker sc2-serve-xelnaga "Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Zeratul/Zeratul/zSMAmbient_Zeratul_Zeratul_005_I serve the \"Xel'naga\"..blue..ogg"
##
bell-maker sc2-I-return 'Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Zurvan/Zurvan/zMission_Zerus01_AncientOneUnnamed_025..sc2-I-return..blue..ogg'

bell-maker sc2-evil-laugh 'Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Zurvan/Zurvan/zMission_Zerus01_AncientOneUnnamed_133_alt1..zerus evil laugh..blue..ogg'

bell-maker sc2-it-is-time 'Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Zurvan/Zurvan/zMission_Zerus03_AncientOneNamed_011..it is time..blue..ogg'

bell-maker sc2-become-primal 'Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Zurvan/Zurvan/zSMAmbient_ZerusZurvan_AncientOneNamed_004..become pure, become primal..blue..ogg'

bell-maker sc2-evo-perfection 'Starcraft/Starcraft II/Heart of the Swarm/PC Computer - StarCraft II Heart of the Swarm - Abathur/Abathur/zSMAmbient_EvolutionMaster_EvolutionMaster_003_perfection, deep in the core, in strands..blue..ogg'
##
bell-maker sc-error 'Starcraft/Starcraft I Brood War/PC Computer - StarCraft Brood War - Other/sounds/perror..sc-error..blue..wav'

# bell-maker sc2- ''
###
## * Insaniquarium Deluxe
bell-maker insaniquarium-sing "Insaniquarium Deluxe/sing..blue..au"
bell-maker insaniquarium-points "Insaniquarium Deluxe/POINTS..blue..ogg"
## * Madagascar
bell-maker penguins-smileandwave "madagascar movie/smileandwave.wav"
## * HP3
bell-maker hp3-platform-movement 'HP3/PC Computer - Harry Potter & the Prisoner of Azkaban - Sound Effects/soundeffects.uax/common/platform_movement.wav'

bell-maker hp3-fail-bean-bonus 'HP3/PC Computer - Harry Potter & the Prisoner of Azkaban - English Dialogue 22/Dialog part 2/pc_lup_Ch1FinalStrFail_2.wav'

bell-maker hp3-be-careful-harry 'HP3/PC Computer - Harry Potter & the Prisoner of Azkaban - English Dialogue 12/Dialog part 1/pc_her_Adv6_7_be careful harry..blue..wav'

bell-maker hp3-water-trickle \
    "$GREENCASE_DIR/HP3/PC Computer - Harry Potter & the Prisoner of Azkaban - Sound Effects/soundeffects.uax/ambience/water_trickle01.wav" \
    "$GREENCASE_DIR/HP3/PC Computer - Harry Potter & the Prisoner of Azkaban - Sound Effects/soundeffects.uax/ambience/water_trickle02.wav" \
    "$GREENCASE_DIR/HP3/PC Computer - Harry Potter & the Prisoner of Azkaban - Sound Effects/soundeffects.uax/ambience/water_trickle03.wav" \
    "$GREENCASE_DIR/HP3/PC Computer - Harry Potter & the Prisoner of Azkaban - Sound Effects/soundeffects.uax/ambience/water_trickle04.wav" \

bell-maker hp3-star-pickup 'HP3/PC Computer - Harry Potter & the Prisoner of Azkaban - Sound Effects/soundeffects.uax/Magic/pickup_star1..blue..wav'
## Sonic:
bell-maker sonic-fx-zone-moved 'Sonic and SEGA All-Stars Racing/PC Computer - Sonic and SEGA All-Stars Racing - General Sound Effects/Sonic and Sega All-Stars Racing/General SFX/MSN_ZONE_MOVED.wav'

bell-maker sonic-fx-ready 'Sonic and SEGA All-Stars Racing/PC Computer - Sonic and SEGA All-Stars Racing - General Sound Effects/Sonic and Sega All-Stars Racing/General SFX/FE_READY.wav'

bell-maker sonic-fx-finish 'Sonic and SEGA All-Stars Racing/PC Computer - Sonic and SEGA All-Stars Racing - General Sound Effects/Sonic and Sega All-Stars Racing/General SFX/HUD_FINISHLINE.wav'
##
aliasfn bell-dl-ready tts-glados1-cached "Media ready to download"

aliasfn bell-files-moved tts-glados1-cached 'files moved!'
##
function bell-m-beeps() {
    : "Plays continuous beeps"
    
    perl -e 'for($i=0;;$i++){
    print pack("n", ((($i*($i>>8|$i>>9)&46&$i>>8))^($i&$i>>13|$i>>6)));
}' | silent ffplay -nodisp -loglevel error -f u8 -ar 8000 -ch_layout mono -i - #: not `play', see [agfi:hear-sox]
}
##
function warn-posture() {
    lo_s=$((60*10)) loop h_warn-posture
}
function h_warn-posture() {
    local o
    o="$(idle-get)" @TRET
    if (( o < 120 )) ; then
        tts-glados1-cached "Correct your posture. The tail should be backward."
    fi
}
##
function bell-entropy-gained {
    tts-glados1-cached "Entropy gained"
}
##
aliasfnq bell-gibberish1-long tts-gateway-g1 'An apple is an edible fruit produced by an apple tree (Malus domestica). Apple trees are cultivated worldwide and are the most widely grown species in the genus Malus. The tree originated in Central Asia, where its wild ancestor, Malus sieversii, is still found today. Apples have been grown for thousands of years in Asia and Europe and were brought to North America by European colonists. Apples have religious and mythological significance in many cultures, including Norse, Greek, and European Christian tradition.'
##
redis-defvar bell_visual_flash1_lock
function bell-visual-flash1 {
    #: @deprecated Flashes the built-in display's brightness, which says nothing
    #: about why. Use [agfi:hs-alert-v2] (`alert'), whose fullscreen flash
    #: settles into a band carrying the message. Kept for one-off use; nothing
    #: in the repo calls it any more.
    ##
    if [[ "$(bell_visual_flash1_lock_get)" == y ]] ; then
        tts-gateway "Flash disabled because of lock"
        return 0
    fi

    trapexits

    bell_visual_flash1_lock_set y # @todo2 use better locking primitives? This is still open to race conditions

    {
        local b off="${1:-0.1}" s="${2:-0.2}" redo="${bell_visual_flash1_redo:-1}" s_after="${bell_visual_flash1_sa:-0.3}"
        b="$(brightness-get)" || return $?
        if (( (b) <= (off + 0.1) )) ; then
            off=0
        fi

        (
            for i in {1..${redo}} ; do
                brightness-set "$off" || return $?
                sleep "$s"
                brightness-set "$b" || return $?
                sleep "$s_after"
            done
        )
    } always {
        brightness-set "$b"
        bell_visual_flash1_lock_del
        trapexits-release
    }
}
##
# aliasfn bell-image-uploaded tts-glados1-cached 'image, uploaded'
aliasfn bell-image-uploaded tts-glados1-cached 'picture, uploaded'
# aliasfn bell-image-uploaded bell-pp-attack-rotational
## LEGO Batman:
bell-maker 'batman-cave-open' 'batman/PlayStation 2 - LEGO Batman - Sound Effects/BATCAVE_BIGDOOR_OPEN.wav'
bell-maker 'batman-victory' 'batman/PlayStation 2 - LEGO Batman - Sound Effects/VICTORY1.wav'
##
bell-maker 'p2-you-look-great' 'PC Computer - Portal 2 - GLaDOS/sp_catapult_fling_sphere_peek_failuretwo02.mp3'

bell-maker 'p2-searching' 'PC Computer - Portal 2 - Turret/turret_search_4..blue..wav'

bell-maker 'p2-target-lost' 'PC Computer - Portal 2 - Turret/turret_search_2..blue..wav'

bell-maker 'p2-target-acquired' 'PC Computer - Portal 2 - Turret/turret_active_2.wav'
##
bell-maker "attention-needed-rk" "${NIGHTDIR}/resources/audio/tts/15.ai/Rise Kujikawa/Your attention is needed.wav"

bell-maker "attention-needed-st" "${NIGHTDIR}/resources/audio/tts/15.ai/sentry\ turret/Your\ attention\ is\ needed.wav"

aliasfn bell-attention-needed bell-attention-needed-st
##
function bell-continuous {
    bell_awaysh=n loop bell-lm-MI
}
aliasfn bellc bell-continuous
##
function bell-ddd {
    bella_zsh_disable1

    if isDarwin ; then
        command say -v cello "di di di di di di di di di di di di di di di di di di di di di di di di di di"
    else
        return 1
    fi
}

function bell-pi {
    bella_zsh_disable1

    if isDarwin ; then
        command say -v cello 3.14159265358979323846264
        #: 3.141592653589793
    else
        return 1
    fi
}
##
function fsay-trinoids {
    bella_zsh_disable1

    if isDarwin ; then
        fsay_r=140 fsay_v=Trinoids fsay "$@"
    else
        return 1
    fi
}

function bell-great-evil {
    fsay-trinoids "Great Evil"
}

function bell-tables-created {
    fsay-trinoids "Tables created"
}

function bell-metrics-loaded {
    fsay-trinoids "Metrics loaded"
}

function bell-reloaded {
    fsay-trinoids "Reloaded"
}

bell-maker "system-booted" "${NIGHTDIR}/resources/audio/tts/weights/glados_v1/System booted.mp3"

function bell-system-booted-v1 {
    fsay-trinoids "System booted"
}

function bell-python-error {
    redo2 2 fsay-trinoids "Python exception occurred"
}

function bell-jupyter-error {
    ##
    # bell-lm-mo-no-right-or-wrong
    ##
    redo2 2 fsay-trinoids "Jupyter exception occurred"
    ##
}
##
function bell-awaiting-commands {
    fsay2 'Awaiting commands!'
}
##
function bell-transcription-ready {
    ##
    # awaysh command say -v Whisper "Transcription ready!"
    #: remove `awaysh` if you want to run using `bell-auto`
    ##
    bell-batman-victory
    ##
}

function bell-gpt {
    awaysh command say -v Whisper -r 90 "GPT"
    #: remove `awaysh` if you want to run using `bell-auto`
}

function h-bell-agent-name {
    : "bounded display-name lookup for <app> <payload> <id>"
    local app="${1}" input="${2}" id="${3}"
    local config_home="${CODEX_HOME:-${HOME}/.codex}"
    whence -p jq >/dev/null 2>&1 || return 1
    if [[ "$app" == Claude ]] ; then
        whence -p agent_session >/dev/null 2>&1 || return 1
    fi

    #: A separate process group lets gtimeout kill the lookup and its children
    #: without process enumeration. Pass function bodies and payload as data;
    #: zsh -f avoids profile startup, dependency installation, and live sessions.
    CODEX_HOME="$config_home" command gtimeout --signal=KILL 2 zsh -f -c '
        function ec { print -r -- "$@"; }
        functions[codex-thread-name]="$1"
        functions[h-bell-agent-name-read]="$2"
        h-bell-agent-name-read "$3" "$4" "$5"
    ' agent-notification-name "${functions[codex-thread-name]}" \
        "${functions[h-bell-agent-name-read]}" "$app" "$input" "$id"
}

function h-bell-agent-name-read {
    : "display name for precisely the session in <app> <payload> <id>"
    #: [agfi:h-bell-agent-name] bounds this whole lookup with gtimeout.
    #: No dependency installer or active-session/profile discovery on this path.
    local app="${1}" input="${2}" id="${3}"
    whence -p jq >/dev/null 2>&1 || return 1

    local name='' transcript=''
    case "$app" in
        Claude)
            whence -p agent_session >/dev/null 2>&1 || return 1
            transcript="$(ec "$input" | command jq --raw-output '.transcript_path | strings')" || return 1
            [[ -n "$transcript" && -f "$transcript" && -r "$transcript" ]] || return 1
            #: The filename wrapper discards readable punctuation and spaces.
            name="$(command agent_session claude name "$transcript")" || return 1
            ;;
        Codex)
            test -n "$id" || return 1
            name="$(codex-thread-name "$id")" || return 1
            ;;
        *) return 1 ;;
    esac

    ec "$name" | command jq --raw-input --slurp --raw-output '
        gsub("[\\s\u0085\u2028\u2029]+"; " ")
        | gsub("[\u0000-\u001f\u007f-\u009f]"; "")
        | sub("^ +"; "") | sub(" +$"; "")
        | if length > 120 then .[:119] + "…" else . end
    '
}

##
#: Subagents wait too, and a fleet of them makes the bells worthless. Whether a
#: subagent's bell rings at all is one global setting, read at call time from a
#: state file, so every agent (and every BrishGarden shell, which is a pool)
#: follows a change at once with no brishz-restart. See ./docs/bell-auto.md.
typeset -g agent_bell_subagents_file="${XDG_STATE_HOME:-${HOME}/.local/state}/night/agent-bell-subagents"

function agent-bell-subagents {
    : "never|os-only|normal|unset|status: how a subagent's bell behaves, for every agent at once

never (the default): no sound, no notification. os-only: sound and desktop notification,
never Telegram. normal: the same as a main agent."
    ##
    local mode="${1:-status}"
    case "$mode" in
        never|os-only|normal)
            command mkdir -p "${agent_bell_subagents_file:h}" @RET
            print -r -- "$mode" > "${agent_bell_subagents_file}" @RET
            ;;
        unset)
            command rm -f -- "${agent_bell_subagents_file}" @RET
            ;;
        status) ;;
        *)
            ecerr "$0: usage: $0 never|os-only|normal|unset|status"
            return 1
            ;;
    esac
    ec "subagent bells: $(h-agent-bell-subagents-mode)"
}

function h-agent-bell-subagents-mode {
    : "the effective subagent bell mode; a set \$agent_bell_subagents beats the state file"
    #: `$(<file)' reads without forking. An unknown value means never: the safe
    #: failure is a quiet subagent, which its parent reports anyway, not a
    #: Telegram flood from a hand-edited typo.
    local mode="${agent_bell_subagents}"
    if test -z "$mode" && test -r "${agent_bell_subagents_file}" ; then
        mode="$(<"${agent_bell_subagents_file}")"
        mode="${mode//[[:space:]]/}"
    fi
    case "$mode" in
        never|os-only|normal) ;;
        '') mode=never ;;
        *)
            ecerr "$0: unknown subagent bell mode ${(qqq)mode}; treating it as never"
            mode=never
            ;;
    esac
    ec "$mode"
}

function h-agent-role-marks {
    : "tmux-set @agent_role for the caller's session: sub|main|unset|status"
    local mode="${1}" opt=@agent_role
    if test -z "${TMUX_PANE}" ; then
        ecerr "$0: not inside tmux (no \$TMUX_PANE); the role is kept on the tmux session"
        return 1
    fi
    case "$mode" in
        sub|main) command tmux set-option -t "${TMUX_PANE}" "$opt" "$mode" @RET ;;
        unset) command tmux set-option -u -t "${TMUX_PANE}" "$opt" @RET ;;
        status) ;;
        *) ecerr "$0: usage: $0 sub|main|unset|status" ; return 1 ;;
    esac
    local own
    own="$(command tmux show-option -qv -t "${TMUX_PANE}" "$opt")"
    ec "$(command tmux display-message -p -t "${TMUX_PANE}" '#{session_name}'): mark ${own:-unset}, role $(h-bell-agent-role "${TMUX_PANE}" "${TMUX_SUBAGENT_NODE:+1}" '')"
}
aliasfn agent-mark-me-as-sub h-agent-role-marks sub
aliasfn agent-mark-me-as-main h-agent-role-marks main
aliasfn agent-mark-me-unset h-agent-role-marks unset
aliasfn agent-mark-me-status h-agent-role-marks status

function h-bell-agent-role {
    : "sub|main for the agent session behind a hook: h-bell-agent-role <pane> <node-p> <id>"
    #: Runs in BrishGarden, which sees none of the agent's environment, so the
    #: hook forwards what it knows as arguments. First hit wins:
    #:   1. an explicit @agent_role on the agent's tmux session (agent-mark-me-as-*);
    #:   2. the agent was launched with TMUX_SUBAGENT_NODE set (tmux-subagents);
    #:   3. its tmux session is named ag--* (the tmux-subagents naming convention);
    #:   4. otherwise main.
    #: The session is the forwarded pane's, or else the one whose @agent_session
    #: identity (left by the agents' own tmux hooks) names this session id,
    #: which covers hooks that forward nothing. One tmux call either way.
    ##
    local pane="${1}" node_p="${2}" id="${3}"
    local line='' name='' role=''

    if test -n "$pane" ; then
        line="$(command tmux display-message -p -t "$pane" '#{session_name}'$'\t''#{@agent_role}' 2>/dev/null)" || line=''
    elif test -n "$id" ; then
        local l
        for l in "${(@f)$(command tmux list-sessions -F '#{session_name}'$'\t''#{@agent_role}'$'\t''#{@agent_session}' 2>/dev/null)}" ; do
            if [[ "${l#*$'\t'*$'\t'}" == *$'\t'"${id}"$'\t'* ]] ; then
                line="$l"
                break
            fi
        done
    fi
    if test -n "$line" ; then
        name="${line%%$'\t'*}"
        role="${${line#*$'\t'}%%$'\t'*}"
    fi

    case "$role" in
        sub|main) ec "$role" ; return 0 ;;
    esac
    if test -n "$node_p" || [[ "$name" == ag--* ]] ; then
        ec sub
    else
        ec main
    fi
}

function h-bell-agent-hook {
    : "shared entry point for the coding-agent hooks

Turns the agent's hook payload into one bell plus a notification, or a notification
alone in a meeting; set bell_auto_stop_mode=auto to ring until the user comes back. The
payload is JSON, taken from the argument after
<app> <engine> <fallback> [--pane=P] [--node=1] [--paseo=ID] or from stdin, and carries
a message only for some hook events (Claude Code's Notification but not its Stop), hence
the fallback. A subagent's bell follows [agfi:agent-bell-subagents]. A session Paseo
runs goes to [agfi:bell-paseo] instead."
    ##
    local app="${1}" engine="${2}" fallback="${3}"
    shift 3
    #: What the agent's environment knows, forwarded by the hook command as
    #: single words through brishzgo: the client quotes argv, preserving
    #: empty values and spaces. The named flags also keep hook identity explicit.
    local pane='' node_p='' paseo='' paseo_given=''
    while (( $# )) ; do
        case "$1" in
            --pane=*) pane="${1#--pane=}" ;;
            --node=*) node_p="${1#--node=}" ;;
            --paseo=*) paseo="${1#--paseo=}" ; paseo_given=y ;;
            *) break ;;
        esac
        shift
    done
    local input="${1}"

    if test -z "$input" && ! test -t 0 ; then
        #: Bounded: an inherited pipe that never closes must not wedge the agent's hook.
        input="$(gtimeout 2 cat)" || input=''
    fi

    local msg='' cwd='' id='' name='' json_p=''
    if test -n "$input" && ec "$input" | command jq --exit-status --slurp \
        'length == 1 and (.[0] | type == "object")' >/dev/null 2>&1 ; then
        json_p=y
        msg="$(ec "$input" | command jq --raw-output '.message | strings' 2>/dev/null)" || msg=''
        cwd="$(ec "$input" | command jq --raw-output '.cwd | strings' 2>/dev/null)" || cwd=''
        id="$(h-bell-agent-payload-id "$input")" || id=''
    fi

    #: Paseo shows its own agents' notifications. A session is a Paseo agent
    #: when an active Paseo record names it as the native session it runs
    #: ([agfi:h-bell-agent-paseo-p]). The forwarded PASEO_AGENT_ID only
    #: decides whether to look: an empty one, from an up-to-date hook outside
    #: Paseo, skips the lookup. A missing one does not, since a Codex process
    #: keeps the notify line it started with, and Paseo's app-servers outlive
    #: config edits.
    if test -n "$id" && { test -z "$paseo_given" || test -n "$paseo" } &&
            h-bell-agent-paseo-p "$id" ; then
        bell-paseo "$app" "$input"
        return $?
    fi

    #: A turn's end (no message: Claude Code's Stop, Codex's turn-complete) is
    #: not rung for a session on an agent-desk node while the desk notifies:
    #: what it needs from the user arrives as its questions and done report.
    #: Prompts that carry a message, such as a permission request, still ring.
    #: agent_desk_bell_on_node=y rings as before. See ./docs/agent-desk.md.
    if test -z "$msg" && test -n "$id" && ! bool "${agent_desk_bell_on_node:-n}" &&
            (( ${+functions[h-agent-desk-on-node-p]} )) && h-agent-desk-on-node-p "$app" "$id" ; then
        return 0
    fi

    #: Before the name lookup, so a silenced subagent costs one tmux call.
    local tlg="${bell_auto_tlg:-auto}"
    if [[ "$(h-bell-agent-role "$pane" "$node_p" "$id")" == sub ]] ; then
        case "$(h-agent-bell-subagents-mode)" in
            never) return 0 ;;
            os-only) tlg=n ;;
        esac
    fi

    if test -n "$json_p" ; then
        name="$(h-bell-agent-name "$app" "$input" "$id" 2>/dev/null)" || name=''
    fi

    #: Desktop fields prioritize the task, then its source, then the actual event.
    #: Keep the complete tagged string below for Telegram and queue bookkeeping.
    local desktop_title="${name:-${cwd:t}}" desktop_subtitle="$app"
    test -n "$desktop_title" || desktop_title='Needs attention'
    if test -n "$name" && test -n "$cwd" ; then
        desktop_subtitle="${cwd:t} · ${app}"
    fi
    local desktop_body="${msg:-Ready for your next instruction.}"
    local desktop_lines=("${(@f)desktop_body}")
    desktop_body="${(F)desktop_lines[1,3]}"
    if (( ${#desktop_body} > 300 || ${#desktop_lines} > 3 )) ; then
        desktop_body="${desktop_body[1,299]}…"
    fi

    #: The project name matters when several sessions are waiting at once, so it goes
    #: in the prefix rather than trailing the message: a batched Telegram is then
    #: scannable down its left edge.
    local tag="${cwd:t}"
    if test -n "$name" ; then
        test -n "$tag" && tag+=' · '
        tag+="$name"
    fi
    test -n "$tag" && tag=" [${tag}]"

    if test -n "$msg" ; then
        msg="${app}${tag}: ${msg}"
    else
        #: The fallback already starts with the agent name, so it only wants the tag.
        msg="${fallback}${tag}"
    fi

    local icon
    icon="$(silence app-icon-get "$app")" || icon=''

    local group
    group="$(h-bell-agent-group "$app" "$cwd" "$id")"

    #: One ring by default: the notification stays until answered, and a ringing
    #: loop per waiting session was mostly noise.
    bell_auto_stop_mode="${bell_auto_stop_mode:-auto-once}" \
    bell_auto_sleep=10 bell_auto_notif_msg="$msg" bell_auto_notif_group="$group" \
        bell_auto_notif_title="$desktop_title" bell_auto_notif_subtitle="$desktop_subtitle" bell_auto_notif_body="$desktop_body" \
        bell_auto_tlg="$tlg" \
        notif_app=agents notif_ignore_dnd_p="${notif_ignore_dnd_p:-n}" notif_image="$icon" notif_group="$group" \
        awaysh bell-auto "$engine"
}

function h-bell-agent-paseo-p {
    : "whether an active Paseo agent runs this native session: h-bell-agent-paseo-p <session-id>"
    #: By session id alone, never by an inherited PASEO_AGENT_ID: everything a
    #: Paseo agent starts inherits that, a claude opened in a tmux pane
    #: included, and such a child has its own session id, so it still rings.
    #: [agfi:paseo-ls] reads the stored records without asking the daemon and
    #: leaves archived agents out, so a Paseo thread resumed by hand rings too.
    ##
    local id="${1}"
    test -n "$id" || return 1
    (( ${+functions[paseo-ls]} )) || return 1

    local rows
    rows="$(paseo-ls --json 2>/dev/null)" || return 1
    print -r -- "$rows" | command jq --exit-status --arg id "$id" \
        'any(.[]; .nativeSessionId == $id)' >/dev/null 2>&1
}

function bell-paseo {
    : "the bell for an agent session that Paseo runs: bell-paseo <app> <payload>

Does nothing for now, since Paseo shows its own notifications."
    return 0
}

function h-bell-agent-payload-id {
    : "the session id an agent's hook payload is about, whichever agent wrote it"
    #: Codex notify also uses `thread-id'; ack must read the same identity.
    ##
    local input="${1}"
    test -n "$input" || return 1

    ec "$input" | command jq --slurp --raw-output '
        if length == 1 and (.[0] | type == "object") then
            .[0] | (.session_id // .thread_id // .["thread-id"] // .conversationId) | strings
        else empty end
    ' 2>/dev/null
}

function h-bell-agent-group {
    : "the notif_group key for one waiting agent session: h-bell-agent-group <app> <cwd> <id>"
    #: "This session is waiting" is one fact per session, so repeats replace the
    #: previous undismissed notification rather than piling up, and answering the
    #: session takes it back ([agfi:h-bell-agent-ack]). Keyed per session when the
    #: payload names one; a coarser key would make a prompt in one session dismiss
    #: another's still-valid notification. Without an id, per app+project: per app
    #: alone, a new project's wait would overwrite another project's still-pending
    #: one, losing exactly the information the [project] tag exists to carry.
    #: See the Notifications section of ./docs/bell-auto.md.
    ##
    local app="${1}" cwd="${2}" id="${3}"

    local group="agent-${app}"
    if test -n "$id" ; then
        group+="-${id}"
    elif test -n "$cwd" ; then
        group+="-${cwd:t}"
    fi

    ec "$group"
}

function h-bell-agent-ack {
    : "hook body for the agent's prompt-submitted event: takes back this session's stored notifications

The user answering the session is proof they saw it, so the desktop notification and
the not-yet-sent Telegram line both go, and its line in any Telegram batch that already
went out is edited out, the message deleted once no line is left. Payload in \$2 or on stdin, as with [agfi:h-bell-agent-hook]. Silent throughout."
    ##
    local app="${1}"
    test -n "$app" || return 0

    local input
    input="$(h-agent-hook-payload "${2}")"
    test -n "$input" || return 0

    local cwd id
    cwd="$(ec "$input" | command jq --slurp --raw-output '
        if length == 1 and (.[0] | type == "object") then .[0].cwd | strings
        else empty end
    ' 2>/dev/null)" || cwd=''
    id="$(h-bell-agent-payload-id "$input")" || id=''

    local group
    group="$(h-bell-agent-group "$app" "$cwd" "$id")"

    notif_app=agents silent notif-os-remove "$group" || true
    silent h-bell-notif-remove "$group" || true
    #: Detached, since it talks to Telegram and the agent's hook must not wait on
    #: the network. Each Telegram call inside is time-bounded.
    awaysh h-bell-tlg-retract "$group"
}
##
function bell-claude-ack {
    h-bell-agent-ack Claude "$@"
}

function bell-codex-ack {
    h-bell-agent-ack Codex "$@"
}
##
function h-bell-codex {
    command say -v Whisper -r 90 "Codex awaits!"
}

function bell-codex {
    h-bell-agent-hook Codex h-bell-codex 'Codex awaits!' "$@"
}

function h-bell-claude {
    ##
    # command say -v Whisper -r 90 "Claude awaits!"
    ##
    bell-sonic-fx-ready
    ##
}

function bell-claude {
    h-bell-agent-hook Claude h-bell-claude 'Claude awaits!' "$@"
}
##
