##
#: One report for every coding agent: what is left of each one's quota, and
#: when it comes back.
#:
#: There is no shared quota API to call -- each agent's status command is its
#: own program with its own transport ([agfi:claude-code-usage-all] talks HTTP,
#: [agfi:codex-status] starts `codex', [agfi:agy-status] starts `agy') -- so
#: this fans out to each selected provider's JSON command, then renders
#: compact aligned account blocks with a shared human-only renderer.
#:
#: The fan-out goes through the repository's GNU parallel wrapper
#: ([agfi:parallelm]) rather than shell job control. Job control
#: would mean either interleaved output or a temporary file per agent; `parallelm'
#: with =--keep-order= already buffers each job and replays them in input
#: order, which keeps provider sections stable and lets the local renderer
#: stream each completed section without waiting for later providers. Jobs
#: run through =brishz_para.dash=, i.e. inside
#: BrishGarden shells, so zshlang functions are callable there -- and so the
#: garden must be restarted (=brishz-restart=) after any edit to the functions
#: below, or it will keep running the versions it loaded at start-up.
#:
#: When the agent-quotas daemon answers ([agfi:h-agent-quotas-p]), all of the
#: above is skipped: =agent-quotas agent-status= renders the same report and
#: JSON from its cache in one call. The fan-out is the fallback.
#:
#: See =docs/agent-usage-armed.md=.
##
#: The agents =agent-quotas agent-status= knows. A call naming any other goes
#: the old way, which reports it as an error section.
typeset -ga agent_status_known_agents=( claude codex agy opencode )
#: Colour of the combined report: =auto= means "colour iff our own stdout is a
#: terminal". An enum rather than a switch, because "decide for me" is a third
#: state that a boolean cannot carry, and it is the default.
typeset -g agent_status_color="${agent_status_color:-auto}"
#: The agents to report on, overriding the default list in
#: [agfi:agent-status]. Also the order the sections come out in.
typeset -ga agent_status_agents
#: How the report draws accounts: =radial= (a dial per account, as on the
#: web panel; kitty images where the terminal shows them, Braille otherwise)
#: or =bars= (a line per window, ticked at how much of it has passed).
typeset -g agent_status_style="${agent_status_style:-radial}"
##
function h-color-mode-p {
    #: Whether an =auto|always|never= colour knob means "colour", with =auto=
    #: decided from the *caller's* own stdout.
    #:
    #: A predicate rather than something that prints =always= or =never=,
    #: because printing would force every caller into a command substitution --
    #: and inside one, fd 1 is a pipe, so =auto= would answer "no colour" even
    #: for a report going straight to the terminal. That is not hypothetical:
    #: it is the bug this shape exists to make unwritable.
    #:
    #: An unrecognized value is said on stderr and answered as "no colour":
    #: plain text is the safe way to be wrong about a colour knob.
    #: Usage: h-color-mode-p [auto|always|never]
    ##
    local mode="${1:-auto}"

    case "${mode}" in
        always)
            return 0
            ;;
        never)
            return 1
            ;;
        auto)
            isOutTty
            ;;
        *)
            ecerr "$0: unknown colour mode: ${mode} (auto, always, never)"
            return 1
            ;;
    esac
}

function h-agent-status-collect {
    #: One compact JSON envelope per provider, for the local human renderer.
    #: Provider JSON contracts remain owned by their original commands.
    local agent="${1}" report='' retcode=0 cache_files='{}' id
    local -a reply
    case "${agent}" in
        claude) report="$(claude-code-usage-all --json 2>/dev/null)" || retcode=$? ;;
        codex) report="$(codex_status_strip_ansi_p=y codex-status --json 2>/dev/null)" || retcode=$? ;;
        agy)
            report="$(agy-status --json 2>/dev/null)" || retcode=$?
            for id in "${(@f)$(ec "${report}" | command jq --raw-output '.[]?.account' 2>/dev/null)}" ; do
                if h-agy-account-info "${id}" 2>/dev/null ; then
                    cache_files="$(ec "${cache_files}" | command jq --arg id "${id}" --arg file "${reply[5]}" '. + {($id): $file}')"
                fi
            done ;;
        *) retcode=2 ;;
    esac
    command jq --null-input --compact-output --arg agent "${agent}" \
        --arg report "${report}" --argjson retcode "${retcode}" --argjson files "${cache_files}" \
        '{agent:$agent, exit:$retcode, report:(try ($report | fromjson) catch null), cache_files:$files}'
}

function h-agent-status-one {
    #: Compatibility entry point for one provider's formatted section.
    local agent="${1}" color="${2:-never}" columns="${3:-80}"
    h-agent-status-collect "${agent}" | command python3 \
        "${NIGHTDIR:-${HOME}/scripts}/python/agent_status_render.py" \
        --columns "${columns}" --color "${color}"
}

function agent-status {
    #: Collect concurrently in the garden; format beside the user's terminal.
    #: Usage: agent-status [--json] [--bars|--radial|--style STYLE] [AGENT...]
    #: AGENTs (claude, codex, agy, opencode: Alibaba's Token Plan and
    #: OpenRouter) override [agfi:agent_status_agents]. =--json=
    #: prints the same accounts as one JSON document instead, for programs such
    #: as the agent-status web panel; see =docs/agent-usage-armed.md=. =--bars=
    #: and =--radial= override [agfi:agent_status_style].
    bella_zsh_disable1
    local format=text style="${agent_status_style:-radial}"
    while (( $# )) ; do
        case "${1}" in
            --json) format=json ;;
            --bars|--radial) style="${1#--}" ;;
            --style) style="${2}" ; shift ;;
            *) break ;;
        esac
        shift
    done
    local color=never columns="${agent_status_columns:-${COLUMNS:-80}}"
    [[ "${columns}" == <1-> ]] || columns=80
    if [[ -t 1 && ! -v NO_COLOR ]] && h-color-mode-p "${agent_status_color:-auto}" ; then
        color=always
    fi
    ensure-cmd python3 jq @RET
    ensure-array agent_status_agents
    local agents=("$@")
    if (( ${#agents} == 0 )) ; then
        agents=("${agent_status_agents[@]}")
    fi
    if (( ${#agents} == 0 )) ; then
        agents=( claude codex agy opencode )
    fi
    #: The agent-quotas daemon already holds every account's reading, so with
    #: it up there is nothing to fan out: one call renders the same document
    #: or report. Colour and width are decided here as below, since its stdout
    #: may be the pager's pipe.
    if (( ${#agents:|agent_status_known_agents} == 0 )) && h-agent-quotas-p ; then
        if [[ "${format}" == json ]] ; then
            command agent-quotas agent-status --json "${agents[@]}"
            return $?
        fi
        #: The height lets the radial report drop its blank lines when it
        #: would not otherwise leave a line for the next prompt.
        local -a cmd=( command agent-quotas agent-status --columns "${columns}" --rows "${LINES:-0}" --color "${color}"
            --absolute "${agent_status_absolute_p:-auto}" --style "${style}" )
        #: Radial dials may be kitty images, which go straight to the
        #: terminal: the pager would count an image's encoded bytes as rows,
        #: page a short report, and show the codes as text. The radial view
        #: is a few lines a provider, so it needs no pager.
        if [[ "${style}" == radial && -t 1 && "${agent_status_graphics:-yes}" != no ]] ; then
            "${cmd[@]}" --graphics auto "${agents[@]}"
            return $?
        fi
        "${cmd[@]}" --graphics no "${agents[@]}" | pager-if-overflow-streaming
        return $?
    fi
    #: The fan-out has no OpenCode reader: leave it out unless asked for.
    if (( ! $# )) ; then
        agents=( ${agents:#opencode} )
    fi
    local render="${NIGHTDIR:-${HOME}/scripts}/python/agent_status_render.py"
    if [[ "${format}" == json ]] ; then
        parallel_halt=never parallelm --keep-order h-agent-status-collect '{}' ::: "${agents[@]}" |
            command python3 "${render}" --format json
        return $?
    fi
    parallel_halt=never parallelm --keep-order h-agent-status-collect '{}' ::: "${agents[@]}" |
        command python3 "${render}" \
            --columns "${columns}" --color "${color}" --absolute "${agent_status_absolute_p:-auto}" |
        pager-if-overflow-streaming
}
aliasfn agst agent-status
aliasfn as agent-status #: @nameconfilct (macOS)
##
