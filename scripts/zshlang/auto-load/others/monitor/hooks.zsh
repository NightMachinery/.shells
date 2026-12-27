##
function lock-security {
    #: SIGHUP makes gpg-agent forget every cached passphrase but keep running.
    #: Killing it instead let whatever used gpg next (an SSH login, cron, a tmux
    #: pane) start the replacement in its own session. The desktop session starts
    #: the agent at login: launchers/gpg-agent/.
    #: A passphrase saved in the Keychain is still fetched again without asking.
    killall -HUP gpg-agent || true
}
##
function h-hook-deluna {
    # Currently implemented via [agfi:deluna], which actually runs it when the computer is unlocked, and also runs it multiple times and when idle etc.
    ##
    lock-security
}
##
function h-hook-lock {
    #: [[id:597345ed-90e6-491b-9c70-43db87bc707d][@good lock_watcher.swift]]
    ##
    h-lunaquit-force-skip-reset

    lock-security

    #: Backgrounded on purpose. [agfi:hammerspoon] is `gtimeout 30s hs -A -t 5',
    #: so a wedged Hammerspoon would otherwise stall locking the screen for
    #: seconds. Disabled by default; see [agfi:audio-guard-trigger-p].
    awaysh-fast audio-guard-on-lock
}

function h-hook-unlock {
    #: [[id:597345ed-90e6-491b-9c70-43db87bc707d][@good lock_watcher.swift]]
    #: @old [agfi:deluna]
    ##
    lock-security

    reval-ecdate last-idle-reset
    reval-ecdate luna-skip-reset

    #: Not gated on any trigger: a mute the guard placed must stay reversible
    #: even if the trigger that placed it has since been turned off. This is the
    #: primary restore path -- the tick deliberately never unmutes.
    reval-ecdate audio-guard-restore

    if false ; then
        # ec $'\n\n'"$0" | sync-append-in "${KARABINER_RESET_LOG}"
        ec $'\n\n'"$0" >> "${KARABINER_RESET_LOG}" @STRUE
        #: I don't want potential lock issues to prevent us from running this.

        karabiner-reset
    fi

    battery-charge-restore-status
    #: If the laptop's battery dies and we turn it on again, our restart hooks won't run but the limit would be reset.

    #: Belt and braces for [agfi:h-hook-wake]. That one runs from
    #: hammerspoon/core/power-watcher.lua; this path is the Swift lock watcher,
    #: so a Hammerspoon that failed to load its config still leaves us with a
    #: usable screen. Foreground: the guard makes the usual case free, and the
    #: screen is already unlocked by the time we get here.
    reval-ecdate h-blackout-release
}
##
function h-hook-wake {
    : "fired when the machine wakes from sleep

Called by hammerspoon/core/power-watcher.lua. Fans out here rather than in the
Lua, for the same reason [agfi:h-hook-audio-output-change] does: the watcher has
a single callback slot, and adding consumers to it there would mean editing the
Lua for each one.

Idempotent -- macOS fires several wake events per wake, and every consumer here
must tolerate being run again."
    ##
    h-blackout-release

    #: Reconcile any expired [agfi:battery-charge-full-for] timer on
    #: wake as belt-and-braces alongside the one-shot LaunchAgent. Fast no-op
    #: (no forks) when no timer file exists.
    battery-charge-reconcile
}
##
function h-hook-audio-output-change {
    : "fired when the default audio output device changes

Called by hammerspoon/core/audio-watcher.lua with the new device's name and
transport, already debounced and filtered to dOut events.

The fan-out lives here rather than in the Lua because hs.audiodevice.watcher is
a module-level singleton with a single callback slot, which audio-watcher.lua
has already claimed. A second consumer calling setCallback would silently
replace it and disable the audio guard, so consumers are added here instead.

Each consumer is isolated: one that fails, or blocks on something slow, must
not stop the others from running."
    local name="${1}" transport="${2}"

    awaysh-fast audio-guard-on-audio-change "$name" "$transport"
    awaysh-fast sony-battery-on-audio-change "$name" "$transport"
    awaysh-fast bose-battery-on-audio-change "$name" "$transport"
}
##
function h-hook-audio-input-change {
    : "fired when the default audio input device changes

Called by hammerspoon/core/audio-watcher.lua with the new device's name and
transport, debounced and filtered to dIn events. Same fan-out rationale as
[agfi:h-hook-audio-output-change]."
    local name="${1}" transport="${2}"

    #: A soft mute ends when the default moves off the built-in mic by any
    #: route; audio-input-soft-mute-p drops the claim when it finds it stale.
    awaysh-fast audio-input-soft-mute-p

    #: The menubar mic glyph would otherwise lag by up to a minute.
    awaysh-fast menubar-refresh
}
##
function tealy-connect-hook {
    # fsay "Tealy connected"

    darwin-net-static-set
    sleep 5
    darwin-net-static-set
}

function wifi-disconnect-hook {
    #: A captive-portal login may have lent the Wi-Fi service the network's
    #: DNS ([agfi:wifi-login-site-dns-switch]); leaving the network is the
    #: last moment to take it back. A no-op when nothing was switched.
    wifi-login-site-dns-restore

    darwin-net-static-unset
    sleep 5
    darwin-net-static-unset
}

function wifi-unknown-connect-hook {
    wifi-login-site-dns-restore

    darwin-net-static-unset
    sleep 5
    darwin-net-static-unset
}
##
