# battery-charge

@Gemini4Neon/high [2026-12-14 Mon]

CLI wrappers for macOS's native Charge Limit (MCL), plus a timed full-charge override (`battery-charge-full-for`).

## Commands

- `battery-charge-status` (`bcs`): prints the current charge mode (`limit 80%` or `full (...)`) and any pending `full-for` deadline.
- `battery-charge-limit [percent=80]` (`bcl`): caps charging at `<percent>` (default `80%`, accepts any limit macOS advertises, e.g. `80`, `85`, `90`, `95`; `100` delegates to `battery-charge-full`) and cancels any pending `full-for` timer.
- `battery-charge-full` (`bcf`): allows charging to `100%` indefinitely and cancels any pending `full-for` timer. If Optimized Battery Charging (OBC) is enabled, also temporarily disables OBC so the battery charges to 100% immediately without permanently turning OBC off.
- `battery-charge-full-for [duration=24h]` (`bcff`): allows charging to `100%` for `<duration>` (parsed by [agfi:dur2sec], e.g. `2h`, `24h`, `2d`), then automatically restores the previous charge limit (default `80%`).
- `battery-charge-full-until-tomorrow`: triggers macOS's built-in "Allow Until Tomorrow" override (resets at 06:00 local time).
- `battery-charge-reconcile`: checks whether a `full-for` deadline has passed and restores the saved limit if so.

## How It Works

### Native macOS Backend (`objective-c/battery_charge_limit.m`)

On Apple Silicon Macs running macOS with native Charge Limit (macOS 26/27+), `objective-c/battery_charge_limit.m` (a `scriptisto` Objective-C helper) dynamically loads `/System/Library/PrivateFrameworks/PowerUI.framework` and talks to `PowerUISmartChargeClient` over XPC (`com.apple.powerui.smartChargeManager`).

- Requires no `sudo`, no third-party daemon, and no direct SMC key writes.
- Stays directly in sync with System Settings -> Battery -> Charging (and `powerd`'s `/Library/Preferences/com.apple.powerd.charging.plist`).
- Note that `PowerUIAgent` logs `"Client does not have necessary entitlement."` for unentitled callers, then services the request normally.
- If a future macOS release removes or locks the private selectors, the helper exits `2` (`EXIT_UNSUPPORTED`) instead of crashing, and the zsh layer falls back to the legacy SMC backend when `/usr/local/bin/smc` is installed.

### Legacy SMC Backend

On older macOS versions without native MCL, `battery.zsh` falls back to `/usr/local/bin/smc` writing the Apple Silicon `CHWA` key (`01` = 80% limit, `00` = no limit) and persisting state in Redis (`battery_charge_limit_p`). You can force a backend with `battery_charge_backend=native` or `battery_charge_backend=smc`.

### Timed Full Charge (`battery-charge-full-for`)

macOS's built-in `temporarilyDisableMCL:` always expires at 06:00 the next morning and does not accept an arbitrary duration. To support custom durations such as `24h` or `3h`:

1. `battery-charge-full-for` saves the target limit to restore (preserving the current limit such as `85%`, or the original target if extending an already-active timer), whether OBC was enabled, and the Unix expiry timestamp to `~/.local/state/battery-charge/full-until`.
2. It disables MCL and (if OBC was on) disables OBC for the duration of the window so OBC cannot silently hold the battery at 80%.
3. It installs a one-shot per-user LaunchAgent (`~/Library/LaunchAgents/com.user.battery-charge-restore.plist`) with `StartCalendarInterval` rounded up to the next whole minute after the deadline. `launchd` fires a missed `StartCalendarInterval` immediately on wake if the Mac slept past it.
4. As belt-and-braces if the Mac was powered off across the deadline, [agfi:h-hook-unlock], [agfi:h-hook-wake], and `launchers/various-darwin.zsh` also call [agfi:battery-charge-reconcile] / [agfi:battery-charge-restore-status]. When no timer file exists, that check is a zero-fork no-op and never clobbers manual System Settings changes.
5. When the timer expires, reconcile restores the saved limit (unless you already re-enabled a limit manually in System Settings, in which case your manual limit is kept), re-enables OBC if we turned it off, and unloads and deletes the LaunchAgent plist and state file.
