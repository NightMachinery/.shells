##
function battery-p {
    if isServer ; then
        return 1
    fi

    if isDarwin ; then
        battery-p-darwin
        return $?
    else
        @NA
    fi
}

function battery-p-darwin {
    pmset -g batt | command rg -q -F "drawing from 'Battery Power'"
}

function battery-status-darwin-full {
    assert isDarwin @RET

    pmset -g batt | command rg InternalBattery | command column -t
    ##
    # mcli battery status
}

function battery-status-all-darwin {
    pmset -g accps
}


function battery-percentage-darwin {
    battery-status-darwin-full | rget '(\d+)%;'
}
##
function power-monitor-darwin {
    sudo powermetrics -i 1000 --poweravg 1 | grep 'Average cumulatively decayed power score' -A 20
}
alias energy-monitor-darwin='power-monitor-darwin'
###
#: Battery charge limit control.
#:
#: On modern macOS (Apple Silicon with native Charge Limit, macOS 26/27+), we
#: drive macOS's own PowerUI MCL setting through `objective-c/battery_charge_limit.m`
#: (no sudo, no background daemon, stays in sync with System Settings -> Battery).
#:
#: On older macOS / firmware without native MCL, we fall back to the legacy
#: Apple Silicon SMC `CHWA` key (fixed 80% upper / 70% lower threshold, requires
#: `/usr/local/bin/smc` and sudo).
#:
#: See `docs/battery-charge-limit.md`.
##
redis-defvar battery_charge_limit_p

typeset -g battery_charge_backend="${battery_charge_backend:-auto}"
typeset -g battery_charge_limit_default="${battery_charge_limit_default:-80}"
typeset -g battery_charge_full_for_default="${battery_charge_full_for_default:-24h}"
typeset -g battery_charge_state_dir="${battery_charge_state_dir:-${HOME}/.local/state/battery-charge}"
typeset -g battery_charge_launchd_label="com.user.battery-charge-restore"
typeset -g battery_charge_log="${battery_charge_log:-${HOME}/logs/battery-charge.log}"

typeset -g smc_command="/usr/local/bin/smc"
typeset -g smc_charge_limit_key="CHWA"
typeset -g smc_charge_limit_status_on="01"
typeset -g smc_charge_limit_status_off="00"

function h-battery-charge-helper {
    local p="${NIGHTDIR:-${HOME}/scripts}/objective-c/battery_charge_limit.m"
    if [[ -x "${p}" ]] ; then
        REPLY="${p}"
        return 0
    fi

    local found
    found="$(whence -p battery_charge_limit.m 2>/dev/null)" || return 1
    REPLY="${found}"
}

function h-battery-charge-native-supported-p {
    isDarwin || return 1

    local REPLY
    h-battery-charge-helper || return 1
    "${REPLY}" supported >/dev/null 2>&1
}

function h-battery-charge-backend {
    isDarwin || return 1

    local pref="${battery_charge_backend:-auto}"
    case "${pref}" in
        native)
            h-battery-charge-native-supported-p || return 1
            REPLY="native"
            return 0
            ;;
        smc)
            test -e "${smc_command}" || return 1
            REPLY="smc"
            return 0
            ;;
        auto)
            if h-battery-charge-native-supported-p ; then
                REPLY="native"
                return 0
            elif test -e "${smc_command}" ; then
                REPLY="smc"
                return 0
            fi
            return 1
            ;;
        *)
            ecerr "$0: unknown battery_charge_backend: ${pref}"
            return 1
            ;;
    esac
}

function h-battery-charge-state-file {
    REPLY="${battery_charge_state_dir}/full-until"
}

function h-battery-charge-timer-plist {
    REPLY="${HOME}/Library/LaunchAgents/${battery_charge_launchd_label}.plist"
}

function h-battery-charge-fmt-epoch {
    local epoch="${1}"
    zmodload -F zsh/datetime b:strftime 2>/dev/null || true
    strftime '%Y-%m-%d %H:%M' "${epoch}"
}

function h-battery-charge-timer-cancel {
    local state_file plist REPLY
    h-battery-charge-state-file
    state_file="${REPLY}"
    h-battery-charge-timer-plist
    plist="${REPLY}"

    if isDarwin ; then
        command launchctl bootout "gui/${UID}/${battery_charge_launchd_label}" 2>/dev/null || true
        if [[ -e "${plist}" ]] ; then
            command rm -f -- "${plist}"
        fi
    fi

    if [[ -e "${state_file}" ]] ; then
        command rm -f -- "${state_file}"
    fi
}

function h-battery-charge-timer-schedule {
    local until_epoch="${1}"
    assert-args until_epoch @RET

    zmodload -F zsh/datetime b:strftime p:EPOCHSECONDS @RET

    #: StartCalendarInterval has minute granularity; round up to the next whole
    #: minute so launchd never fires before until_epoch.
    local fire_epoch=$(( ((until_epoch + 59) / 60) * 60 ))
    if (( fire_epoch <= EPOCHSECONDS )) ; then
        fire_epoch=$(( EPOCHSECONDS + 60 ))
    fi

    local m d H M
    strftime -s m '%m' "${fire_epoch}"
    strftime -s d '%d' "${fire_epoch}"
    strftime -s H '%H' "${fire_epoch}"
    strftime -s M '%M' "${fire_epoch}"
    m=$(( 10#${m} ))
    d=$(( 10#${d} ))
    H=$(( 10#${H} ))
    M=$(( 10#${M} ))

    local plist REPLY
    h-battery-charge-timer-plist
    plist="${REPLY}"

    command mkdir -p -- "${plist:h}" "${battery_charge_log:h}" @RET

    local launchd_path="${HOME}/.cargo/bin:/opt/homebrew/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin"
    command cat > "${plist}" <<EOF
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
	<key>Label</key>
	<string>${battery_charge_launchd_label}</string>
	<key>ProgramArguments</key>
	<array>
		<string>/bin/zsh</string>
		<string>-c</string>
		<string>battery-charge-reconcile</string>
	</array>
	<key>EnvironmentVariables</key>
	<dict>
		<key>HOME</key>
		<string>${HOME}</string>
		<key>PATH</key>
		<string>${launchd_path}</string>
	</dict>
	<key>StartCalendarInterval</key>
	<dict>
		<key>Month</key>
		<integer>${m}</integer>
		<key>Day</key>
		<integer>${d}</integer>
		<key>Hour</key>
		<integer>${H}</integer>
		<key>Minute</key>
		<integer>${M}</integer>
	</dict>
	<key>ProcessType</key>
	<string>Background</string>
	<key>StandardOutPath</key>
	<string>${battery_charge_log}</string>
	<key>StandardErrorPath</key>
	<string>${battery_charge_log}</string>
</dict>
</plist>
EOF

    command launchctl bootout "gui/${UID}/${battery_charge_launchd_label}" 2>/dev/null || true
    if ! command launchctl bootstrap "gui/${UID}" "${plist}" ; then
        ecerr "$0: launchctl bootstrap failed for ${plist}; unlock/wake hooks will still enforce the deadline"
        return 1
    fi
}

function h-battery-charge-state-write {
    local until_epoch="${1}" restore_limit="${2}" restore_obc="${3}" duration_secs="${4}"
    assert-args until_epoch restore_limit restore_obc duration_secs @RET

    zmodload -F zsh/datetime p:EPOCHSECONDS @RET

    local state_file REPLY
    h-battery-charge-state-file
    state_file="${REPLY}"

    command mkdir -p -- "${state_file:h}" @RET
    local tmp_file="${state_file}.tmp.$$"
    {
        ec "until_epoch=${until_epoch}"
        ec "restore_limit=${restore_limit}"
        ec "restore_obc=${restore_obc}"
        ec "created_epoch=${EPOCHSECONDS}"
        ec "duration_secs=${duration_secs}"
    } > "${tmp_file}" || return $?
    command mv -f -- "${tmp_file}" "${state_file}" @RET
}

function h-battery-charge-native-limit {
    local limit="${1:-${battery_charge_limit_default}}"

    local helper REPLY
    h-battery-charge-helper @RET
    helper="${REPLY}"

    ecgray "$0 (${limit}%)"
    "${helper}" set "${limit}" @RET
}

function h-battery-charge-native-full {
    local disable_obc_mode="${1:-temp}"

    local helper REPLY
    h-battery-charge-helper @RET
    helper="${REPLY}"

    local raw
    raw="$("${helper}" status)" @RET
    local -A st=()
    local k v
    while IFS='=' read -r k v ; do
        [[ -n "${k}" ]] && st[$k]="${v}"
    done <<< "${raw}"

    ecgray "$0"
    "${helper}" disable @RET

    if [[ "${st[obc_state]:-0}" == "1" ]] ; then
        case "${disable_obc_mode}" in
            off)
                "${helper}" obc-disable || true
                ;;
            temp)
                #: Let charging reach 100% now without turning off the user's
                #: Optimized Battery Charging preference for future days.
                "${helper}" obc-temp-disable || true
                ;;
            none)
                ;;
        esac
    fi
}

function h-battery-charge-smc-limit {
    assert test -e "${smc_command}" @RET

    ecgray "$0"
    reval-ecgray sudo "${smc_command}" -k "${smc_charge_limit_key}" -w "${smc_charge_limit_status_on}" @RET

    assert battery_charge_limit_p_set true @RET
}

function h-battery-charge-smc-full {
    assert test -e "${smc_command}" @RET

    ecgray "$0"
    reval-ecgray sudo "${smc_command}" -k "${smc_charge_limit_key}" -w "${smc_charge_limit_status_off}" @RET

    assert battery_charge_limit_p_set false @RET
}

function battery-charge-limit {
    : "usage: battery-charge-limit [<percent=80>]
Caps battery charging at <percent> (default 80%; 100 delegates to battery-charge-full) and cancels any full-for timer."
    #: [[id:34b5f3ab-988c-4fdb-93d6-1d0ba6b964f2][battery-charge-limit-enable]]
    if ! isDarwin ; then
        @NA
        return $?
    fi

    local limit="${1:-${battery_charge_limit_default}}"
    if [[ "${limit}" == "100" ]] ; then
        battery-charge-full
        return $?
    fi

    local backend REPLY
    if ! h-battery-charge-backend ; then
        ecerr "$0: neither native macOS Charge Limit nor ${smc_command} is available"
        return 1
    fi
    backend="${REPLY}"

    local state_file restore_obc="0"
    h-battery-charge-state-file
    state_file="${REPLY}"
    if [[ -f "${state_file}" ]] ; then
        local k v
        while IFS='=' read -r k v ; do
            [[ "${k}" == "restore_obc" ]] && restore_obc="${v}"
        done < "${state_file}"
    fi

    h-battery-charge-timer-cancel

    if [[ "${backend}" == "native" ]] ; then
        h-battery-charge-native-limit "${limit}" @RET
        if [[ "${restore_obc}" == "1" ]] ; then
            h-battery-charge-helper && "${REPLY}" obc-enable || true
        fi
    else
        h-battery-charge-smc-limit @RET
    fi
}

function battery-charge-full {
    : "usage: battery-charge-full
Allows charging to 100% indefinitely and cancels any full-for timer."
    if ! isDarwin ; then
        @NA
        return $?
    fi

    local backend REPLY
    if ! h-battery-charge-backend ; then
        ecerr "$0: neither native macOS Charge Limit nor ${smc_command} is available"
        return 1
    fi
    backend="${REPLY}"

    local state_file restore_obc="0"
    h-battery-charge-state-file
    state_file="${REPLY}"
    if [[ -f "${state_file}" ]] ; then
        local k v
        while IFS='=' read -r k v ; do
            [[ "${k}" == "restore_obc" ]] && restore_obc="${v}"
        done < "${state_file}"
    fi

    h-battery-charge-timer-cancel

    if [[ "${backend}" == "native" ]] ; then
        if [[ "${restore_obc}" == "1" ]] ; then
            h-battery-charge-helper && "${REPLY}" obc-enable || true
        fi
        h-battery-charge-native-full temp @RET
    else
        h-battery-charge-smc-full @RET
    fi
}

function battery-charge-full-until-tomorrow {
    : "usage: battery-charge-full-until-tomorrow
Uses macOS's built-in 'Allow Until Tomorrow' override (resets at 06:00)."
    if ! isDarwin ; then
        @NA
        return $?
    fi

    local helper REPLY
    h-battery-charge-helper @RET
    helper="${REPLY}"

    h-battery-charge-timer-cancel

    ecgray "$0"
    "${helper}" temp-disable @RET
}

function battery-charge-full-for {
    : "usage: battery-charge-full-for [<duration=24h>]
Allows charging to 100% for <duration> (default 24h), then restores the previous limit."
    if ! isDarwin ; then
        @NA
        return $?
    fi

    local dur="${1:-${battery_charge_full_for_default}}"
    local secs
    secs="$(dur2sec "${dur}")" @RET
    if (( secs <= 0 )) ; then
        ecerr "$0: duration must be positive: ${dur}"
        return 1
    fi

    local backend REPLY
    if ! h-battery-charge-backend ; then
        ecerr "$0: neither native macOS Charge Limit nor ${smc_command} is available"
        return 1
    fi
    backend="${REPLY}"

    zmodload -F zsh/datetime p:EPOCHSECONDS @RET
    local until_epoch=$(( EPOCHSECONDS + secs ))

    local state_file restore_limit="" restore_obc=""
    h-battery-charge-state-file
    state_file="${REPLY}"

    #: If a full-for timer is already active, keep its original restore target
    #: instead of capturing 100% / OBC-off as the state to restore.
    if [[ -f "${state_file}" ]] ; then
        local k v
        while IFS='=' read -r k v ; do
            case "${k}" in
                restore_limit) restore_limit="${v}" ;;
                restore_obc) restore_obc="${v}" ;;
            esac
        done < "${state_file}"
    fi

    if [[ "${backend}" == "native" ]] ; then
        local helper
        h-battery-charge-helper @RET
        helper="${REPLY}"

        if [[ -z "${restore_limit}" || -z "${restore_obc}" ]] ; then
            local raw
            raw="$("${helper}" status)" @RET
            local -A st=()
            local k v
            while IFS='=' read -r k v ; do
                [[ -n "${k}" ]] && st[$k]="${v}"
            done <<< "${raw}"

            if [[ -z "${restore_limit}" ]] ; then
                if [[ "${st[mcl_state]:-0}" == "1" ]] && (( ${st[mcl_limit]:-100} < 100 )) ; then
                    restore_limit="${st[mcl_limit]}"
                else
                    restore_limit="${battery_charge_limit_default}"
                fi
            fi

            if [[ -z "${restore_obc}" ]] ; then
                if [[ "${st[obc_state]:-0}" == "1" ]] ; then
                    restore_obc="1"
                else
                    restore_obc="0"
                fi
            fi
        fi

        #: Disable OBC as well during the window so macOS cannot hold at 80% for
        #: Optimized Battery Charging; reconcile/limit restores it afterwards.
        h-battery-charge-native-full off @RET
    else
        restore_limit="${restore_limit:-${battery_charge_limit_default}}"
        restore_obc="0"
        h-battery-charge-smc-full @RET
    fi

    h-battery-charge-state-write "${until_epoch}" "${restore_limit}" "${restore_obc}" "${secs}" @RET
    h-battery-charge-timer-schedule "${until_epoch}" || true

    local until_str
    until_str="$(h-battery-charge-fmt-epoch "${until_epoch}")"
    ecgray "$0: full charge enabled for $(seconds-fmt-short "${secs}") (restoring ${restore_limit}% limit at ${until_str})"
}

function battery-charge-reconcile {
    : "usage: battery-charge-reconcile
If a full-for deadline has passed, restores the charge limit and clears the timer."
    isDarwin || return 0

    local state_file REPLY
    h-battery-charge-state-file
    state_file="${REPLY}"
    [[ -f "${state_file}" ]] || return 0

    local -A td=()
    local k v
    while IFS='=' read -r k v ; do
        [[ -n "${k}" ]] && td[$k]="${v}"
    done < "${state_file}"

    local until_epoch="${td[until_epoch]:-0}"
    local restore_limit="${td[restore_limit]:-${battery_charge_limit_default}}"
    local restore_obc="${td[restore_obc]:-0}"

    zmodload -F zsh/datetime p:EPOCHSECONDS @RET
    if (( EPOCHSECONDS < until_epoch )) ; then
        return 0
    fi

    local backend
    if ! h-battery-charge-backend ; then
        return 0
    fi
    backend="${REPLY}"

    if [[ "${backend}" == "native" ]] ; then
        local helper
        h-battery-charge-helper @RET
        helper="${REPLY}"

        local raw
        raw="$("${helper}" status)" @RET
        local -A st=()
        while IFS='=' read -r k v ; do
            [[ -n "${k}" ]] && st[$k]="${v}"
        done <<< "${raw}"

        #: If the user already re-enabled a limit manually in System Settings,
        #: keep their chosen limit rather than clobbering it.
        if [[ "${st[mcl_state]:-0}" != "1" ]] ; then
            ecgray "$0: full-for expired; restoring ${restore_limit}% limit"
            h-battery-charge-native-limit "${restore_limit}" @RET
        else
            ecgray "$0: full-for expired; limit already enabled (${st[mcl_limit]}%)"
        fi

        if [[ "${restore_obc}" == "1" ]] ; then
            "${helper}" obc-enable || true
        fi
    else
        ecgray "$0: full-for expired; restoring SMC limit"
        h-battery-charge-smc-limit @RET
    fi

    h-battery-charge-timer-cancel
}

function battery-charge-restore-status {
    : "usage: battery-charge-restore-status
Reconciles any expired full-for timer; on legacy SMC Macs, also reapplies the saved Redis state."
    isDarwin || return 0

    local state_file REPLY
    h-battery-charge-state-file
    state_file="${REPLY}"

    if [[ -f "${state_file}" ]] ; then
        battery-charge-reconcile
        return $?
    fi

    #: Native macOS Charge Limit persists across sleep, reboot and battery drain
    #: on its own; never clobber changes the user made in System Settings. Only
    #: the legacy SMC backend needs Redis restoration on unlock/boot, so skip
    #: probing when no SMC binary is installed.
    if [[ ! -e "${smc_command}" ]] ; then
        return 0
    fi

    local backend
    if ! h-battery-charge-backend ; then
        return 0
    fi
    backend="${REPLY}"
    if [[ "${backend}" == "native" ]] ; then
        return 0
    fi

    retry ensure-redis @RET

    local status_p
    status_p="$(battery_charge_limit_p_get)" @TRET

    if bool "${status_p}" ; then
        reval-ecgray battery-charge-limit
    else
        reval-ecgray battery-charge-full
    fi
}

function battery-charge-status {
    : "usage: battery-charge-status
Prints the current battery charge limit state and any active full-for deadline."
    if ! isDarwin ; then
        @NA
        return $?
    fi

    local backend REPLY
    if ! h-battery-charge-backend ; then
        ecerr "$0: neither native macOS Charge Limit nor ${smc_command} is available"
        return 1
    fi
    backend="${REPLY}"

    local timer_note=""
    local state_file
    h-battery-charge-state-file
    state_file="${REPLY}"
    if [[ -f "${state_file}" ]] ; then
        local -A td=()
        local k v
        while IFS='=' read -r k v ; do
            [[ -n "${k}" ]] && td[$k]="${v}"
        done < "${state_file}"

        zmodload -F zsh/datetime p:EPOCHSECONDS 2>/dev/null || true
        local until_epoch="${td[until_epoch]:-0}"
        local restore_limit="${td[restore_limit]:-${battery_charge_limit_default}}"
        local until_str
        until_str="$(h-battery-charge-fmt-epoch "${until_epoch}")"
        local rem=$(( until_epoch - EPOCHSECONDS ))
        if (( rem > 0 )) ; then
            timer_note="until ${until_str}, $(seconds-fmt-short "${rem}") left; restores ${restore_limit}%"
        else
            timer_note="expired at ${until_str}; pending restore to ${restore_limit}%"
        fi
    fi

    if [[ "${backend}" == "native" ]] ; then
        local helper
        h-battery-charge-helper @RET
        helper="${REPLY}"

        local raw
        raw="$("${helper}" status)" @RET
        local -A st=()
        local k v
        while IFS='=' read -r k v ; do
            [[ -n "${k}" ]] && st[$k]="${v}"
        done <<< "${raw}"

        case "${st[mcl_state]:-unknown}" in
            1)
                if [[ -n "${timer_note}" ]] ; then
                    ec "limit ${st[mcl_limit]}% (pending timer ${timer_note})"
                else
                    ec "limit ${st[mcl_limit]}%"
                fi
                ;;
            3)
                if [[ -n "${timer_note}" ]] ; then
                    ec "full (temporarily until tomorrow 06:00; ${timer_note})"
                else
                    ec "full (temporarily until tomorrow 06:00)"
                fi
                ;;
            0)
                if [[ -n "${timer_note}" ]] ; then
                    ec "full (100%, ${timer_note})"
                elif [[ "${st[obc_state]:-0}" == "1" ]] ; then
                    ec "full (100%, OBC on)"
                else
                    ec "full (100%)"
                fi
                ;;
            *)
                ec "$0: unknown native MCL state: ${st[mcl_state]:-?} (limit=${st[mcl_limit]:-?}%)"
                ;;
        esac
    else
        assert test -e "${smc_command}" @RET

        local status_raw
        status_raw="$(reval-ec sudo "${smc_command}" -k "${smc_charge_limit_key}" -r)"
        status_raw="$(ec "${status_raw}" | rget '\(bytes (\d+)\)')"

        case "${status_raw}" in
            "${smc_charge_limit_status_on}")
                ec "limit 80%"
                ;;
            "${smc_charge_limit_status_off}")
                if [[ -n "${timer_note}" ]] ; then
                    ec "full (${timer_note})"
                else
                    ec "full"
                fi
                ;;
            *)
                ec "$0: unknown ${smc_charge_limit_key} status: ${status_raw}"
                ;;
        esac
    fi
}

aliasfn bcs battery-charge-status
aliasfn bcl battery-charge-limit
aliasfn bcf battery-charge-full
aliasfn bcff battery-charge-full-for
###
function last-power-AC-get {
  local unplugged_time
  unplugged_time="$(pmset -g log | rg --ignore-case 'using AC\b' | tail -1 | awk '{print $1, $2, $3}')" @TRET

  local unplugged_timestamp
  unplugged_timestamp="$(gdate -d "$unplugged_time" +"%s")" @TRET

  if fn-isTop ; then
      ecgray "${unplugged_time}"
  fi

  ec "${unplugged_timestamp}"
}
##
