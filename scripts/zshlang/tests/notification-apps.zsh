#!/usr/bin/env zsh
# Run in a fresh loaded shell. All transports and app builds are inert fixtures.
(
    setopt localoptions pipefail
    unsetopt errexit
    local fixture
    fixture="$(command mktemp -d "${TMPDIR:-/tmp}/notification-apps.XXXXXX")" || exit 1
    trap 'command rm -rf -- "$fixture"' EXIT
    local original_home="$HOME" test_bin="${fixture}/bin"
    command mkdir -p "$test_bin"
    local -x HOME="${fixture}/home" TEST_NOTIFY_LOG="${fixture}/calls"
    local profile app_file
    for profile in 'Agent Bells' 'Night Mail' 'Agent Done' ; do
        app_file="${HOME}/Applications/${profile}.app/Contents/MacOS/terminal-notifier"
        command mkdir -p "${app_file:h}"
        print -r -- '#!/bin/sh
printf "%s\\n" "$0" "$@" >> "$TEST_NOTIFY_LOG"' > "$app_file"
        command chmod +x "$app_file"
    done
    function isServer { return 1; }
    function isDarwin { return 0; }
    function reval-timeout { shift; "$@"; }
    function check {
        [[ "$2" == "$3" ]] || {
            print -ru2 -- "FAIL: $1; expected ${(qqq)3}, got ${(qqq)2}"
            exit 1
        }
    }
    local notif_ignore_dnd_p=n notif_group=agent-session notif_image=''
    notif_app=agents notif_subtitle='[source]' notif-os '[title]' '$(printf inert)' || exit 1
    local log="$(<"$TEST_NOTIFY_LOG")"
    [[ "$log" == *'Agent Bells.app/Contents/MacOS/terminal-notifier'* ]] || exit 1
    [[ "$log" != *-ignoreDnD* ]] || exit 1
    [[ "$log" == *'\[title]'* && "$log" == *'\$(printf inert)'* && "$log" == *'\[source]'* ]] || exit 1
    command rm "$TEST_NOTIFY_LOG"
    unset notif_ignore_dnd_p
    notif_app=agents notif-os title message || exit 1
    [[ "$(<"$TEST_NOTIFY_LOG")" != *-ignoreDnD* ]] || exit 1
    command rm "$TEST_NOTIFY_LOG"
    notif_app=agents notif_ignore_dnd_p=y notif-os title message || exit 1
    [[ "$(<"$TEST_NOTIFY_LOG")" == *-ignoreDnD* ]] || exit 1
    command rm "$TEST_NOTIFY_LOG"
    #: An empty message would make terminal-notifier print its help instead.
    notif_app=agents notif-os 'Timer: tea' '' || exit 1
    local -a empty_body=("${(@f)$(<"$TEST_NOTIFY_LOG")}")
    check empty-body-title "${empty_body[$(( ${empty_body[(Ie)-title]} + 1 ))]}" '\'
    check empty-body-message "${empty_body[$(( ${empty_body[(Ie)-message]} + 1 ))]}" '\Timer: tea'
    command rm "$TEST_NOTIFY_LOG"
    notif_app=agents notif-os '' '' 2>/dev/null && exit 1
    [[ ! -e "$TEST_NOTIFY_LOG" ]] || exit 1
    notif-os-dismiss-agent || exit 1
    check agent-only-dismiss "$(<"$TEST_NOTIFY_LOG")" "${HOME}/Applications/Agent Bells.app/Contents/MacOS/terminal-notifier"$'\n-remove\nALL'
    command rm "$TEST_NOTIFY_LOG"
    notif_app=mail notif-os-remove mail-session || exit 1
    check mail-only-dismiss "$(<"$TEST_NOTIFY_LOG")" "${HOME}/Applications/Night Mail.app/Contents/MacOS/terminal-notifier"$'\n-remove\nmail-session'
    command rm "$TEST_NOTIFY_LOG"

    # Capture a real completion alert at the app boundary, then execute its
    # argv with an inert zopen to prove the filename stays a literal argument.
    local report="${fixture}/report 'quoted' \$(printf inert) [x].org"
    report="${report:A}"
    local -a notif_on_click=()
    h-agent-done-announce codex 'Paseo agent' 'Fixture task' "${report}"
    local -a posted=("${(@f)$(<"$TEST_NOTIFY_LOG")}") click
    check done-app "${posted[1]}" "${HOME}/Applications/Agent Done.app/Contents/MacOS/terminal-notifier"
    [[ "${posted[(Ie)-onClick]}" != 0 && "${posted[(Ie)-ignoreDnD]}" == 0 ]] || exit 1
    local click_json="${posted[$(( ${posted[(Ie)-onClick]} + 1 ))]#\\}"
    click=("${(@f)$(print -r -- "$click_json" | command jq --raw-output '.[]')}")
    check done-click-report "${click[5]}" "$report"
    check done-click-shell "${click[1]}" "${${commands[zsh]}:a}"
    check done-title "${posted[$(( ${posted[(Ie)-title]} + 1 ))]}" '\Fixture task'
    check done-body "${posted[$(( ${posted[(Ie)-message]} + 1 ))]}" '\Codex · View report'
    [[ "${posted[(Ie)-subtitle]}" == 0 && "${posted[(Ie)-contentImage]}" == 0 ]] || exit 1
    command mkdir "${fixture}/click-env"
    print -r -- 'function aliasfn { :; }
alias -g "@RET= || return \$?"
source "$TEST_AGENT_DONE_SOURCE"
function hammerspoon { print -r -- org.gnu.Emacs; }
function assert-args { :; }
function zopen { print -rl -- "$1" "$front_app_cached" > "$TEST_NOTIFY_LOG"; }' > "${fixture}/click-env/.zshenv"
    local -x TEST_AGENT_DONE_SOURCE="${NIGHTDIR}/zshlang/auto-load/others/agent-done.zsh"
    ZDOTDIR="${fixture}/click-env" "${click[@]}" || exit 1
    check done-click-literal-path "$(<"$TEST_NOTIFY_LOG")" "$report"$'\norg.gnu.Emacs'
    command rm "$TEST_NOTIFY_LOG"
    function notif-app-install { print -r -- unexpected-build >> "$TEST_NOTIFY_LOG"; return 1; }
    command rm -f "${HOME}/Applications/Agent Bells.app/Contents/MacOS/terminal-notifier"
    notif-os-dismiss-agent || exit 1
    [[ ! -e "$TEST_NOTIFY_LOG" ]] || { print -ru2 -- 'FAIL: dismissal installed a helper'; exit 1; }

    # Exercise the real agent hook through the bell ladder, keeping all other
    # transports inert. Verify routing identity and DND default reach notif.
    function awaysh { "$@"; }
    function app-icon-get { return 0; }
    function isLocal { return 0; }
    function bella_zsh_disable1 { return 0; }
    function h-bell-agent-role { ec main; }
    function oneinstance-setup { ec fixture; }
    function h-bell-claude { return 0; }
    function notif {
        print -r -- "${notif_app}:${notif_ignore_dnd_p}" > "$TEST_NOTIFY_LOG"
        print -rl -- "$notif_title" "$notif_subtitle" "$notif_body" > "${fixture}/card"
    }
    local bell_auto_stop_mode=bell+notif bell_auto_tlg=n bell_auto_notif_alert=n
    local bell_auto_exit=() bell_skip_first='' bell_auto_sf=''
    unset notif_ignore_dnd_p
    bell-claude 'fixture' </dev/null >/dev/null || exit 1
    check hook-dnd-default "$(<"$TEST_NOTIFY_LOG")" agents:n
    notif_ignore_dnd_p=y bell-claude 'fixture' </dev/null >/dev/null || exit 1
    check hook-dnd-opt-in "$(<"$TEST_NOTIFY_LOG")" agents:y
    function h-bell-agent-name { ec 'Useful task'; }
    bell-claude '{"session_id":"card","cwd":"/tmp/project","message":"First line\nSecond line"}' </dev/null >/dev/null || exit 1
    check hook-card "$(<"${fixture}/card")" $'Useful task\nproject · Claude\nFirst line\nSecond line'
    function h-bell-agent-name { return 1; }
    function notif-os-remove { print -r -- "${notif_app}:$1" > "$TEST_NOTIFY_LOG"; }
    function h-bell-notif-remove { return 0; }
    function h-bell-tlg-retract { return 0; }
    bell-claude-ack '{"session_id":"fixture","cwd":"/tmp/test"}' </dev/null || exit 1
    check hook-ack-identity "$(<"$TEST_NOTIFY_LOG")" agents:agent-Claude-fixture
    print -r -- 'notification-apps: all checks passed'
)
