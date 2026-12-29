#!/usr/bin/env zsh
# Run in a fresh loaded shell: zsh -c 'source "$NIGHTDIR/zshlang/tests/agent-desk.zsh"'.
# Every transport is an inert fixture; all values are made up.
(
    setopt localoptions pipefail
    unsetopt errexit
    local fixture
    fixture="$(command mktemp -d "${TMPDIR:-/tmp}/agent-desk-test.XXXXXX")" || exit 1
    trap 'command rm -rf -- "$fixture"' EXIT
    function check {
        [[ "$2" == "$3" ]] || {
            print -ru2 -- "FAIL: $1; expected ${(qqq)3}, got ${(qqq)2}"
            exit 1
        }
    }
    function notif {
        print -rl -- "${notif_app}" "${notif_group}" "${notif_title}" "${notif_body}" \
            "${notif_ignore_dnd_p}" "${notif_tlg}" "${notif_on_click[@]}" > "${fixture}/card"
    }
    function notif-os-remove { print -r -- "${notif_app}:$1" > "${fixture}/removed"; }
    #: Telegram, faked: sends print id 501; deletes fail when test_delete_fails is
    #: set, and edits too when test_edit_fails names Telegram's error.
    local test_delete_fails='' test_edit_fails=''
    function tsend {
        print -r -- "${(j:|:)@}" >> "${fixture}/tsend"
        case "$1" in
            delete) test -z "${test_delete_fails}" ;;
            edit) test -z "${test_edit_fails}" || { print -ru2 -- "tsend: Cannot edit: ${test_edit_fails}"; return 1; } ;;
            *) print -r -- 501 ;;
        esac
    }
    function tsend-calls {
        test -e "${fixture}/tsend" && command cat "${fixture}/tsend"
        command rm -f -- "${fixture}/tsend"
    }
    local away=n
    function h-agent-desk-away-p { bool "${away}"; }
    function payload {
        command jq --null-input --compact-output --arg kind "$1" --arg level "$2" --argjson local "$3" \
            --arg channel "${4-}" --arg handle "${5-}" --arg cause "${6-}" '
            { action: "notify", display_id: "q-7f3a", path: "example-proj/rerun-nov/coord",
              local: $local, agent_desk: "/opt/example/bin/agent-desk",
              channel: $channel, handle: $handle, dest: "example-chat",
              url: "https://desk.example.net/#/p/example-proj/rerun-nov/coord?item=q-7f3a",
              project: "example-proj", class: ($kind + "-" + $level), agent_title: "Rerun coordinator",
              event: { id: "01JEXAMPLE0000000000000001", kind: $kind, level: $level,
                       host: "host-b", title: "Which split\tfor the rerun?",
                       body: "Reuse the cache, or **regenerate** it?" } }
            + (if $cause == "" then {} else { cause: { kind: $cause } } end)'
    }

    local handle
    handle="$(payload ask blocked true | agent-desk-notify)" || exit 1
    check desktop-handle "${handle}" agent-desk-01JEXAMPLE0000000000000001
    local -a card=("${(@f)$(<"${fixture}/card")}")
    check app "${card[1]}" desk
    check group "${card[2]}" agent-desk-01JEXAMPLE0000000000000001
    check title "${card[3]}" 'Which split for the rerun?'
    check body "${card[4]}" 'example-proj/rerun-nov/coord · blocked'
    check blocked-respects-dnd "${card[5]}" n
    check no-tlg-through-notif "${card[6]}" n
    local page='https://desk.example.net/#/p/example-proj/rerun-nov/coord?item=q-7f3a'
    local done_report="${fixture}/report.org"
    print -r -- report > "${done_report}"
    function click-of {
        #: [KIND LEVEL [JQ_FILTER]]: what a click on that item's card runs.
        payload "$1" "$2" true | command jq --compact-output --arg report "${done_report}" "${3:-.}" |
            agent-desk-notify >/dev/null || exit 1
        local -a card=("${(@f)$(<"${fixture}/card")}")
        print -r -- "${card[7,-1]}"
    }
    if isDarwin ; then
        #: A click must not start this shell again: it goes straight to the browser.
        local agent_desk_tabs_app="${fixture}/Tabs.app"
        check click-without-helper "$(click-of ask blocked)" "/usr/bin/open ${page}"
        command mkdir -p "${agent_desk_tabs_app}/Contents/MacOS"
        print -r -- '' > "${agent_desk_tabs_app}/Contents/MacOS/agent-desk-tabs"
        command chmod +x "${agent_desk_tabs_app}/Contents/MacOS/agent-desk-tabs"
        check click-helper "$(click-of ask blocked)" "/usr/bin/open -n -g -a ${agent_desk_tabs_app} --args ${page}"
        check click-new-tab "$(agent_desk_open_reuse_tab=n ; click-of ask blocked)" "/usr/bin/open ${page}"
        check click-done-without-report "$(click-of done '')" "/usr/bin/open -n -g -a ${agent_desk_tabs_app} --args ${page}"
    fi
    check click-done-report "$(click-of done '' '.event.meta.report = $report')" '/opt/example/bin/agent-desk open q-7f3a'
    check click-no-dashboard "$(click-of ask blocked 'del(.url)')" '/opt/example/bin/agent-desk open q-7f3a'
    check click-odd-address "$(click-of ask blocked '.url = "-a Calculator"')" '/opt/example/bin/agent-desk open q-7f3a'
    check desktop-sends-no-telegram "$(tsend-calls)" ''

    payload ask blocked false | agent-desk-notify >/dev/null || exit 1
    card=("${(@f)$(<"${fixture}/card")}")
    check remote-body "${card[4]}" 'example-proj/rerun-nov/coord · blocked · @host-b'

    payload tell notify true | agent-desk-notify >/dev/null || exit 1
    card=("${(@f)$(<"${fixture}/card")}")
    check notice-body "${card[4]}" 'example-proj/rerun-nov/coord · notice'
    check notice-respects-dnd "${card[5]}" n

    # The remote channel: one rich Telegram message, its handle the dest and id.
    handle="$(payload ask blocked true remote | agent-desk-notify)" || exit 1
    check remote-handle "${handle}" $'example-chat\t501'
    local sent
    sent="$(tsend-calls)"
    [[ "$sent" == '--print-ids|--parse-mode=rich|--|example-chat|**Which split for the rerun?**'$'\n''example-proj/rerun-nov/coord · blocked question · Rerun coordinator · q-7f3a'* ]] ||
        { print -ru2 -- "FAIL: remote send: ${sent}"; exit 1; }
    [[ "$sent" == *'[Open on the desk](https://desk.example.net/#/p/example-proj/rerun-nov/coord?item=q-7f3a)'* &&
        "$sent" == *'<details><summary>Details</summary>'*'Reuse the cache, or **regenerate** it?'*'</details>' ]] ||
        { print -ru2 -- "FAIL: remote text: ${sent}"; exit 1; }

    # A picture placed in the text would make Telegram refuse the message.
    check remote-pictures "$(h-agent-desk-link-ids '{}' <<<$'See ![One of three](att:2) and ![](att:x.png).\n![Web](https://example.net/a.png)\n`![kept](att:1)`')" \
        $'See 🖼 One of three and 🖼 picture.\n🖼 [Web](https://example.net/a.png)\n`![kept](att:1)`'

    # Taking back: a card by its handle, an old card by its id, a Telegram
    # message by deleting it, or past 48 hours by editing it down.
    payload ask blocked true '' agent-desk-01JEXAMPLE0000000000000001 | agent-desk-dismiss || exit 1
    check dismiss "$(<"${fixture}/removed")" desk:agent-desk-01JEXAMPLE0000000000000001
    command rm "${fixture}/removed"
    payload ask blocked true | agent-desk-dismiss || exit 1
    check dismiss-old "$(<"${fixture}/removed")" desk:agent-desk-01JEXAMPLE0000000000000001
    payload ask blocked true remote $'example-chat\t501' answer | agent-desk-dismiss || exit 1
    check dismiss-remote "$(tsend-calls)" 'delete|--|example-chat|501'
    test_delete_fails=y
    payload ask blocked true remote $'example-chat\t501' answer | agent-desk-dismiss || exit 1
    check dismiss-remote-old "$(tsend-calls)" $'delete|--|example-chat|501\nedit|--|example-chat|501|✓ answered: Which split for the rerun?'
    #: Deleted by hand already: nothing is left to take back, which is success.
    test_edit_fails=MessageIdInvalidError
    payload ask blocked true remote $'example-chat\t501' answer | agent-desk-dismiss 2>/dev/null ||
        { print -ru2 -- "FAIL: dismiss of a message already gone"; exit 1; }
    tsend-calls >/dev/null
    test_edit_fails=FloodWaitError
    payload ask blocked true remote $'example-chat\t501' answer | agent-desk-dismiss 2>/dev/null &&
        { print -ru2 -- "FAIL: dismiss succeeded on another Telegram error"; exit 1; }
    tsend-calls >/dev/null
    test_delete_fails='' test_edit_fails=''

    away=y
    agent-desk-away-p || exit 1
    away=n
    agent-desk-away-p && exit 1

    # A done report opens the report itself.
    function h-agent-done-open-report { print -r -- "$1" > "${fixture}/opened"; }
    print -r -- '* fabricated report' > "${fixture}/report.org"
    command jq --null-input --compact-output --arg r "${fixture}/report.org" '
        { action: "open", display_id: "d-k2m9", path: "example-proj/rerun-nov/coord", local: true,
          event: { id: "01JEXAMPLE0000000000000002", kind: "done", meta: { report: $r } } }' |
        agent-desk-open || exit 1
    check open-report "$(<"${fixture}/opened")" "${fixture}/report.org"

    # agent-done's hooks, against a fake agent-desk that logs its calls.
    command mkdir -p "${fixture}/bin"
    print -r -- '#!/bin/sh
printf "%s|" "$@" >> "$FAKE_DESK_LOG"; printf "\n" >> "$FAKE_DESK_LOG"
case "$1" in
  show) printf "%s\n" "{\"needs_you\":[{\"items\":[{\"display_id\":\"q-7f3a\",\"event\":{\"level\":\"blocked\",\"title\":\"Which split?\"}},{\"display_id\":\"q-b2c4\",\"event\":{\"level\":\"default\",\"title\":\"Drop it?\"}}]}]}" ;;
  done) cat >> "$FAKE_DESK_LOG"; echo d-k2m9 ;;
  whoami) [ "$AI_AGENT:$CLAUDE_CODE_SESSION_ID$CODEX_THREAD_ID" = "claude-code:sess-on-node" ] || exit 1; echo example-proj/r1/coord ;;
esac' > "${fixture}/bin/agent-desk"
    command chmod +x "${fixture}/bin/agent-desk"
    local -x FAKE_DESK_LOG="${fixture}/desk-calls"
    (
        path=( "${fixture}/bin" "${path[@]}" )
        rehash
        check desk-open "$(h-agent-done-desk-open)" 'q-7f3a  Which split?'
        agent_done_summary='All six figures regenerated.' h-agent-done-desk-file 'Figures done' "${fixture}/report.org" >/dev/null || exit 1
        # The turn-end bell's test: on a node, and the desk notifies.
        local -x FAKE_DESK_LOG="${fixture}/desk-calls-whoami"
        print -r -- 'notify_command = "x"' > "${fixture}/notifies.toml"
        local -x AGENT_DESK_CONFIG="${fixture}/notifies.toml"
        h-agent-desk-on-node-p Claude sess-on-node || exit 1
        h-agent-desk-on-node-p Claude sess-elsewhere && exit 1
        h-agent-desk-on-node-p Codex sess-on-node && exit 1
        AGENT_DESK_CONFIG="${fixture}/none.toml" h-agent-desk-on-node-p Claude sess-on-node && exit 1
        # A url opens the dashboard page.
        print -r -- '#!/bin/sh
printf "%s\n" "$*" > "$FAKE_OPENED"' > "${fixture}/bin/open"
        command cp "${fixture}/bin/open" "${fixture}/bin/xdg-open"
        command chmod +x "${fixture}/bin/open" "${fixture}/bin/xdg-open"
        rehash
        local -x FAKE_OPENED="${fixture}/opened-url"
        # Never talk to a real browser: tab reuse is off, and without the
        # helper app it declines, so the caller opens the URL itself.
        agent_desk_tabs_app="${fixture}/no-such.app" h-agent-desk-open-tab 'https://desk.example.net/#/' && exit 1
        local agent_desk_open_reuse_tab=n
        payload tell notify true | agent-desk-open || exit 1
        check open-url "$(<"${FAKE_OPENED}")" 'https://desk.example.net/#/p/example-proj/rerun-nov/coord?item=q-7f3a'
        true
    ) || exit 1
    check desk-file "$(command tail -n 2 "${FAKE_DESK_LOG}")" "done|--title|Figures done|--report|${fixture}/report.org|"$'\nAll six figures regenerated.'

    function h-agent-desk-base-url-guess { return 1; }
    #: This machine's private values for the installer must not leak in.
    unset agent_desk_base_url agent_desk_remote_label agent_desk_ssh_hosts agent_desk_sync_mode \
        agent_desk_sync_hub agent_desk_sync_peers agent_desk_host_listen agent_desk_host_tailnet_port
    XDG_CONFIG_HOME="${fixture}/config" agent-desk-config-install >/dev/null || exit 1
    [[ "$(<"${fixture}/config/agent-desk/config.toml")" == *"-c agent-desk-notify"* ]] || exit 1
    [[ "$(<"${fixture}/config/agent-desk/config.toml")" == *'remote_label = "Telegram"'* ]] || exit 1
    local -A agent_desk_ssh_hosts=( host-b host-b.example.net )
    XDG_CONFIG_HOME="${fixture}/config2" agent-desk-config-install --base-url 'https://desk.example.net/' \
        --ssh-host host-c=host-c.example.net --remote-label Phone >/dev/null || exit 1
    local cfg="$(<"${fixture}/config2/agent-desk/config.toml")"
    [[ "$cfg" == *'away_command = "'*'-c agent-desk-away-p"'* && "$cfg" == *'base_url = "https://desk.example.net/"'* &&
        "$cfg" == *'remote_label = "Phone"'* &&
        "$cfg" == *$'[ssh_hosts]\n"host-b" = "host-b.example.net"\n"host-c" = "host-c.example.net"'* ]] ||
        { print -ru2 -- "FAIL: config: ${cfg}"; exit 1; }
    unset agent_desk_ssh_hosts
    # [sync] and [host] come from variables and flags, and only when given.
    [[ "$(<"${fixture}/config/agent-desk/config.toml")" != *'[sync'* &&
        "$(<"${fixture}/config/agent-desk/config.toml")" != *'[host]'* ]] ||
        { print -ru2 -- 'FAIL: [sync] or [host] written without values'; exit 1; }
    local agent_desk_sync_hub=host-a
    local -A agent_desk_sync_peers=( host-a 'https://host-a.example.net/ctl/desk/' )
    XDG_CONFIG_HOME="${fixture}/config3" agent-desk-config-install \
        --sync-peer host-b=https://host-b.example.net:7740/ --host-tailnet-port 0 >/dev/null || exit 1
    cfg="$(<"${fixture}/config3/agent-desk/config.toml")"
    [[ "$cfg" == *$'\n[sync]\n'*$'\nmode = "hub"\nhub = "host-a"\n\n[sync.peers]\n"host-a" = "https://host-a.example.net/ctl/desk/"\n"host-b" = "https://host-b.example.net:7740/"\n\n[host]\ntailnet_port = 0\n'* ]] ||
        { print -ru2 -- "FAIL: sync config: ${cfg}"; exit 1; }
    if (( ${+commands[agent-desk]} )) ; then
        AGENT_DESK_HOME="${fixture}/desk3" AGENT_DESK_CONFIG="${fixture}/config3/agent-desk/config.toml" \
            AGENT_DESK_HOST=host-b command agent-desk sync status >/dev/null ||
            { print -ru2 -- 'FAIL: agent-desk refused the sync config'; exit 1; }
    fi
    # A machine's own tables survive a rewrite.
    print -r -- $'[[on_file]]\nname = "Scan"\nmatch = "*.apk"\ncommand = "scan \\"$1\\""' > "${fixture}/config3/agent-desk/config.local.toml"
    XDG_CONFIG_HOME="${fixture}/config3" agent-desk-config-install --force >/dev/null || exit 1
    cfg="$(<"${fixture}/config3/agent-desk/config.toml")"
    [[ "$cfg" == *$'\n[[on_file]]\nname = "Scan"\nmatch = "*.apk"\ncommand = "scan \\"$1\\""' ]] ||
        { print -ru2 -- "FAIL: local config: ${cfg}"; exit 1; }
    # What agent-desk's config loader refuses is refused before anything is written.
    function refused {
        XDG_CONFIG_HOME="${fixture}/refused" agent-desk-config-install "$@" 2>/dev/null &&
            { print -ru2 -- "FAIL: installer accepted: $*"; exit 1; }
        test -e "${fixture}/refused" && { print -ru2 -- "FAIL: installer wrote a config for: $*"; exit 1; }
        true
    }
    refused --sync-mode star
    refused --sync-hub host-z
    refused --sync-hub ''
    refused --sync-peer host-c=ftp://host-c.example.net/
    refused --sync-peer host-c=https:///ctl/desk/
    refused --host-tailnet-port 70000
    refused --host-listen 127.0.0.1
    unset agent_desk_sync_hub agent_desk_sync_peers
    refused --sync-hub host-a
    refused --sync-peer host-a=https://host-a.example.net/
    XDG_CONFIG_HOME="${fixture}/config" agent-desk-config-install 2>/dev/null && exit 1
    # A config naming a notifier is what lets agent-done skip its own card.
    AGENT_DESK_CONFIG="${fixture}/config/agent-desk/config.toml" h-agent-desk-notifies-p || exit 1
    AGENT_DESK_CONFIG="${fixture}/none.toml" h-agent-desk-notifies-p && exit 1
    print -r -- 'open_command = "x"' > "${fixture}/open-only.toml"
    AGENT_DESK_CONFIG="${fixture}/open-only.toml" h-agent-desk-notifies-p && exit 1
    print -r -- 'agent-desk: all checks passed'
)
