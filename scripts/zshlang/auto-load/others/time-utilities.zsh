##
alias timezone-set-i-linux='sudo dpkg-reconfigure tzdata'

function timezone-set {
    local tz="${1:-Asia/Tehran}" force="${timezone_force}"
    assert-args tz @RET

    if isLinux ; then
        sudo timedatectl set-timezone "$tz"
        #: This doesn't work in some containers:
        #: https://stackoverflow.com/questions/43907925/ubuntu-timedatectl-fails-in-docker-container

        if bool "$force" ; then
            sudo dash -c 'echo "$timezone" > /etc/timezone'
            sudo mv /etc/localtime /etc/localtime.bak
            sudo dpkg-reconfigure -f noninteractive tzdata
        fi
    else
        @NA
    fi
}

function timezone-get {
    local mode="${1:-long}"

    if isLinux ; then
        if [[ "$mode" == 'long' ]] ; then
            timedatectl | rget "^\s*Time zone:\s+(.*)"
        elif [[ "$mode" == 'numeric' ]] ; then
            timedatectl | rget "^\s*Time zone:.*\((\+\d+)"
        elif [[ "$mode" == 'name' ]] ; then
            timedatectl | rget "^\s*Time zone:\s+(\S+)"
        fi
    else
        @NA
    fi
}

function TZ-set-from-system {
    export TZ="$(timezone-get name)"
}
##
function h_timer-bell {
    tts-glados1-cached "The time is now up, commander"
    #: `msg' is [agfi:timer]'s, in scope here. One id, so each repeat of the loop
    #: re-flashes the same band instead of stacking another. Violet is used by
    #: nothing else, so a finished timer is recognisable at a glance, and the
    #: flash is held longer than the default 0.35s to be noticed.
    alert_id=timer-bell alert_color=violet alert_flash=1.5 awaysh alert "${msg:-Time is up}"
    ##
    # awaysh tts-gateway-i2 "Deploy the delayed sequence." ;  tts-gateway-i1 "Deploy the delayed sequence."
    # awaysh tts-gateway-i2 "Deploy the delayed sequence." ;  awaysh tts-gateway-i1 "Deploy the delayed sequence." ; tts-gateway "Deploy the delayed sequence."
    ##
    # bell-pp-electricity
    # bell-visual-flash1
}

function timer {
    doc aliased to timer with noglob
    local t=$1 cmd=("${@[2,-1]}") notify="${timer_notify:-y}" msg="${timer_msg}"

    #: This is a heuristic to allow for a message to be passed as arguments.
    local cmd_head="${cmd[1]}"
    if ! isDefined "${cmd_head}" && test -z "${msg}" ; then
        msg="${cmd[*]}"
        cmd=()
    fi

    test -z "$cmd[*]" && cmd=(reval-env lo_s=20 loop h_timer-bell)

    ecgray "cmd:"$'\n  '"$(gquote "${cmd[@]}")"$'\n\n'msg:$'\n  '"$msg"$'\n'

    sleep-neon $(($t * 60)) && {
        if bool $notify ; then
            local header='Timer' body="${msg}"
            if (( t == 0 )) ; then
                header="Alarm"
            fi
            if test -z "$body" ; then
                #: terminal-notifier refuses an empty message.
                body="Time is up"
                (( t != 0 )) && body="${t} min are up"
            fi

            #: The one caller that bypasses Do Not Disturb by default.
            notif_ignore_dnd_p="${notif_ignore_dnd_p:-y}" notif-os "$header" "$body"
        fi

        mark-me-if-unmarked "TIMER"
        reval "$cmd[@]"
        # eval ${(q+@)@[2,-1]:-${(z)/#/loop ot-play-happybirthday}}
    }
}
noglobfn timer
##
#: =menu-stopwatch= is used in [[NIGHTDIR:zshlang/menubar/date.sh]]
#: @todo Implement =menu-stopwatch-pause=. We can store a =paused_duration= which we subtract from the total duration when displaying the time passed.

function menu-stopwatch-start {
    local stopwatch_name="${1:-default}"

    redism SET "menu_stopwatch_start_${stopwatch_name}" "$EPOCHREALTIME"
}

function menu-stopwatch-delete {
    local stopwatch_name="${1:-default}"

    redism DEL "menu_stopwatch_start_${stopwatch_name}"
}

function menu-stopwatch-text-get {
    #: Function to get the elapsed time in mm:ss format
    ##
    local stopwatch_name="${1:-default}"
    local format="${menu_stopwatch_format:-default}"

    local start_time="$(redism GET "menu_stopwatch_start_${stopwatch_name}")"
    if [[ -z "$start_time" ]]; then
        ecerr "$0: Stopwatch not set"
        return 1
    fi

    local current_time="$EPOCHREALTIME"

    local elapsed_seconds=$(( ${current_time} - ${start_time} ))

    local minutes=$((elapsed_seconds / 60))

    local seconds=$((elapsed_seconds % 60))

    if [[ "$format" == min ]] ; then
        printf "%d\n" "$minutes"
        # printf "%02d\n" "$minutes"
    else
        printf "%02d:%02d\n" "$minutes" "$seconds"
    fi
}
##
typeset -g marker_alarm_at='ALARM_AT'
function alarm-at {
    local at="$1" msg="${@[2,-1]}"
    assert-args at marker_alarm_at @RET

    ecgray "now: $(datej-all-long-time)"

    local brishzgo="${BRISHZGO_BIN:-${commands[brishzgo]:-${HOME}/go/bin/brishzgo}}"
    ec "$(gquote "$brishzgo" --) awaysh-named ${marker_alarm_at} @opts msg $(gquote-sq "$msg") @ timer 0" | command at "${=at}"
}
aliasfn unix-at alarm-at
##
function h_timer-late {
    local i="${prv_loop_iteration}" i_dur="$lo_s"

    ##
    # now using awaysh
    # i_dur=$(( i_dur + 5.3 )) # compensate for our time budget
    ##
    local bell_awaysh=no hear_loudidle=no
    local m=$(( int(i * i_dur / 60) ))
    alert_id=timer-late alert "${m} minutes late"
    bell-lm-whattimeisit
    if (( m <= 200 )) ; then
        tts-glados1-cached "$m minutes late ... so so late"'!'
    else
        tts-glados1-cached 'I'\''m late, I'\''m late! For a very important date! No time to say '\''hello, goodbye,'\'' I'\''m late, I'\''m late, I'\''m late!'
    fi
}
function timer-late() {
    @opts notify no @ timer "${1:-30}" eval lo_s="${2:-60}" loop awaysh h_timer-late
}
noglobfn timer-late
##
function stopwatch {
    local precision="${1:-3}"
    if [ "$precision" -eq 0 ]; then
        start="$(gdate '+%s')"
    else
        start="$(gdate "+%s%${precision}N")"
    fi

    {
        # colorfg 40 200 30 ;
        Bold
        while true; do
            if [ "$precision" -eq 0 ]; then
                now="$(gdate '+%s')"
                time="$((now - start))"
                printf "%s\r" "$(gdate -u -d "@$time" '+%H:%M:%S')"
            else
                now="$(gdate "+%s%${precision}N")"
                time="$((now - start))"
                seconds="$((time / 10**precision))"
                subseconds="$((time % 10**precision))"
                printf "%s.%0${precision}d\r" "$(gdate -u -d "@$seconds" '+%H:%M:%S')" "$subseconds"
            fi
        done
    } always { resetcolor }
}
##
function time-from-human {
    local days="${time_from_human_days:-${time_from_human_day:-${time_from_human_d:-0}}}"
    local hours="${time_from_human_hours:-${time_from_human_hour:-${time_from_human_h:-0}}}"
    local minutes="${time_from_human_mins:-${time_from_human_min:-${time_from_human_m:-0}}}"
    local secs="${time_from_human_secs:-${time_from_human_sec:-${time_from_human_s:-0}}}"

    local total_secs=$((days*24*60*60 + hours*60*60 + minutes*60 + secs))
    local date_in_time=$(( EPOCHSECONDS + total_secs ))

    ecbold "Days: $days, Hours: $hours, Minutes: $minutes, Seconds: $secs"
    ecbold "$(TZ="${TZ:-Asia/Tehran}" gdate -d "@${date_in_time}" +'%Y-%m-%d %A %H:%M:%S')"

    ec "$total_secs" |
        cat-copy-if-tty
}
##
