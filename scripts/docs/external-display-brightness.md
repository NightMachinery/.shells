# external display brightness

Makes `brightness-get` / `-set` / `-inc` / `-dec` work on external monitors, not
just the built-in panel, and lets a specific display be picked when several are
attached.

The logic is `zshlang/auto-load/others/system.zsh`.

## Why there are two backends

nriley `brightness` (`~/code/misc/brightness`, installed to
`/usr/local/bin/brightness`) talks to IOKit, which only built-in panels expose.
Point it at an external monitor and it gives up:

    $ brightness -l
    brightness: unable to get brightness of display 0x2
    display 0: main, active, awake, online, external, ID 0x2

Install it with `ensure-dep-brightness` (`brew install --HEAD brightness`).
HEAD matters: the 1.2 bottle predates nriley's Apple Silicon support, so on an
M2 it lists the built-in panel but cannot read or set it, and a blackout leaves
it lit. A blackout runs that install first, once, in its detached job; the listing itself
never installs and fails with an assert when the tool is missing. Before
2026-10-26 a fresh Mac had no step that installed it, so Hyper+Shift+F1 failed
silently.

External monitors are reached over DDC/CI instead, through `m1ddc` — a separate
protocol spoken over the video link itself, and Apple Silicon only. Neither tool
can do the other's job, so each display is driven by whichever one can reach it:

    internal   nriley `brightness`, IOKit.   Built-in panels.
    ddc        `m1ddc`, DDC/CI.              External panels, Apple Silicon.
    none       nothing can drive it.

`brightness-displays` reports which is which. The two tools number displays
differently — `brightness -l` numbers every display from 0 and `m1ddc display
list` numbers only the DDC-capable ones from 1 — so the listings are joined on
the CGDirectDisplayID, which both print (`ID 0x2` and `Display ID: 2`).

## Commands

    brightness-displays             # every display and its backend
    brightness-get     [sel]        # 0..1, one line per selected display
    brightness-set 0.5 [sel]
    brightness-inc 0.1 [sel]
    brightness-dec 0.1 [sel]

`brightness-off` and `brightness-on` (`zshlang/auto-load/others/power.zsh`) sit
on top of these and needed no changes, as do the hyper+F1/F2 and
hyper+shift+F1/F2 bindings in `hammerspoon/core/window-media-bindings.lua`.
The blackout chord has since grown a third rung, hyper+cmd+F1, and it is the one
that does not use any of this. It ends whatever blackout is up, turns the panel
off and locks the session, in the order of `display-off-lock`:
`h-blackout-release`, then the panel off, then the lock. Since 2026-09-30 the
last two are done in Lua (`blackoutLockNow` in
`hammerspoon/core/blackout-lock.lua`), because `os-lock` needed a `CGSession`
binary that macOS 14 no longer ships (it now locks through Hammerspoon when the
binary is missing). Nothing here is left asserted afterwards,
and the way back is whatever wakes a sleeping display rather than anything of
ours. It was built the other way first, as a blackout that locked, and that
combination has no exit: the keep-blank loop goes on writing brightness 0 at a
login window where the brightness keys cannot win and no chord is delivered at
all. See "Blackout keyboard lock" in `hammerspoon/docs/hammerspoon.md`.

`brightness-displays` prints TSV — index, backend, backend-local id, `main`,
built-in/external, name, CGDirectDisplayID, display UUID:

    0	internal	0	-	built-in	Built-in	1	<UUID>
    1	ddc		1	main	external	ACME X270Q	2	<UUID>

The CGDirectDisplayID is what `hs.screen:id()` returns, which is how blanking
finds the right screen to gamma out, and the UUID is what
`hs.screen:getUUID()` returns.

## Contrast

Contrast rides along on the same 0..1 scale, with the same selectors and the
same shape as the brightness commands:

    contrast-get     [sel]
    contrast-set 0.5 [sel]
    contrast-inc 0.1 [sel]
    contrast-dec 0.1 [sel]

    contrast-get-ddc [n]            # the backend leaves, by m1ddc display number
    contrast-set-ddc 0.5 [n]
    contrast-inc-ddc 0.1 [n]

It is **DDC-only**. IOKit exposes no contrast at all, so a built-in panel has a
brightness backend and no contrast one. That is not a special case in the
dispatch: both families go through `h-display-level-dispatch <family> <selector>
<op>`, which looks the leaf `<family>-<op>-<backend>` up by name and reports the
displays it cannot drive, one per line, rather than failing the whole call.
Absent means unsupported, so the day a `contrast-set-internal` exists it starts
working with no change to the dispatch. `h-brightness-dispatch` is now a
one-line wrapper that passes `brightness`.

Unlike the blanking family, contrast gets no selector-suffixed forms (no
`contrast-set-all`), for the same reason `brightness-set-all` does not exist:
`contrast-set` takes its value first, so the suffix would sit where the value
goes. Use `contrast-set 0.5 all`.

**hyper+ctrl+F1/F2** steps it from the keyboard, the way hyper+F1/F2 steps
brightness, with the same coalescing and the same band: see "The level band"
below, and "Why contrast is on ctrl" in `hammerspoon/docs/hammerspoon.md` for
why that modifier and not alt.

Contrast matters more than it looks, because blanking floors it: see "Blanking"
below. A blackout that ends without restoring contrast leaves a washed-out
panel that `brightness-set` cannot fix, because brightness is not the axis that
moved.

## Selectors

Everything defaults to `main`, matching what the hardware brightness keys do.
Nothing touches a second monitor unless asked to.

    main        (default)  the display macOS considers main: the menu-bar one
    primary                the same, under Hammerspoon's name for it
    all                    every display
    internal, built-in     built-in panel(s)
    external, ddc          external panel(s)
    id:<n>                 by CGDirectDisplayID, what hs.screen:id() returns
    uuid:<U>               by display UUID, what hs.screen:getUUID() returns
    <integer>              index, as listed by brightness-displays
    <anything else>        regex, matched against the display name

Beware the name clash. zsh's `main` is the display with the menu bar, which
Hammerspoon calls *primary*, while Hammerspoon's `hs.screen.mainScreen()` is
the screen of the focused window. So Hammerspoon never sends `main`: it
resolves the screen it means itself and sends `id:<n>`. The UUID is the
stable identity. The CGDirectDisplayID can change when a display is
unplugged and replugged, but `brightness-displays` reports the UUID (from
m1ddc's listing, which covers the built-in panel too) as its 8th field, and
it is the same value Hammerspoon sees.

So:

    brightness-set 0.3 all          # dim everything
    brightness-set 0.3 external     # leave the laptop panel alone
    brightness-set 0.3 'ACME.*'     # by name
    brightness-get all              # one reading per line

A selector matching nothing is an error, as is a selector that resolves to a
display with no backend — an external panel on a machine without `m1ddc`, say.

## Knobs

Environment variables, overridable per call.

    brightness_display       main   default selector, when none is passed
    brightness_ddc_max       100    denominator for the 0..1 <-> luminance conversion
    brightness_ddc_retries   3      re-reads allowed for a corrupt DDC reading

    display_black_fallback_brightness       where a level lands on restore when
    display_black_fallback_contrast         neither its reading nor a last-good one is known
    display_black_restore_floor_brightness  the lowest level a restore writes, and the
    display_black_restore_floor_contrast    lowest fresh reading a blackout believes
    display_level_last_good_prefix          redis key prefix of the last-good levels
    display_black_full_s   60     how often the keep-blank loop repeats a full pass
    ddc_log_file, ddc_log_max_kb            the DDC log; see "The DDC log"

The values live in `system.zsh`, next to each knob.

`m1ddc` can report a panel's own ceiling, but that is an extra DDC round trip on
every call and virtually every monitor answers 100. `brightness-ddc-max` asks,
if you want to check yours and pin the variable.

## Blanking: "brightness 0" means two different things

    display-black-on     [sel]
    display-black-off    [sel]     # bare: restores everything that was blanked
    display-black-toggle [sel]
    display-black-p                # is anything blanked?

Each of those, plus `brightness-off` / `brightness-on`, has `-main`, `-all`,
`-internal` and `-external` suffixed forms:

    display-black-on-all
    display-black-toggle-external
    brightness-off-all

Every one of those also has a `-loop` version, suffixed last
(`display-black-on-all-loop`); see "Keeping it blank" below.

A blackout started from a hyper chord can be held back for a few seconds first,
to show a note you left for yourself on the way into the dark:

    alert-at-next-blackout <text ...>   # append lines; reads stdin with no args
    alert-at-next-blackout-show         # what the next blackout will show
    alert-at-next-blackout-last         # what the last one showed
    alert-at-next-blackout-clear        # drop it, moved aside rather than deleted

Those four are in `power.zsh`, but nothing in the shell reads the note: the
blackout side is Hammerspoon's, which shows the file and moves it aside on its
own. See "The blackout note" in `hammerspoon/docs/hammerspoon.md`.

The suffixed names above are generated rather than written out, so grepping the
source for `brightness-off-all-loop` finds only its callers and never a
definition. Two nested `h_aliasfn` loops build them from the base name and the
selector — one
in `system.zsh` for the `display-black-*` family, one in `power.zsh` for
`brightness-off` / `brightness-on` — which means the assembled string appears
nowhere in the repository. Ask the shell instead of grep:

    whence -w brightness-off-all-loop     # -> shell function
    agfi brightness-off-loop              # the real body it forwards to

Only this family gets them. `brightness-get-internal` and `brightness-get-ddc`
already exist as *backend* helpers taking a display index, and `brightness-set`
takes its value first, so `brightness-set-all 0.5` would put the selector where
the value goes.

The reason this is not just `brightness-set 0`:

    built-in   IOKit brightness 0 really does cut the backlight. The panel goes
               black and nothing else is needed.
    external   DDC luminance 0 is the *dimmest backlight setting*, not off. The
               panel stays visibly lit — a grey glow, not a dark screen.

So external panels get the image blacked in software with a zero gamma table
(`hs.screen:setGamma`), with DDC luminance and contrast floored underneath it so
what leaks through the backlight is as dark as the hardware allows. Built-in
panels are left alone gamma-wise; the backlight being off is enough, and not
touching their gamma keeps the working display's colour intact.

Neither is a power-off. The backlight on an external panel is still running, so
this saves nothing and still glows faintly in a dark room. `display-off` /
`displaysleep` (`pmset displaysleepnow`) remain the only real power saving, at
the cost of sleeping every display and waking on any keypress.

`display-black-on` records each display's prior brightness and contrast in redis
(`display_black_saved`), and `display-black-off` puts those exact values back —
so unlike the old fixed 0.435, you land where you started.

It is idempotent: run on a display that is already blanked, it re-applies the
zeros and the gamma table but keeps the levels it remembered the first time. It
has to be, because a blanked display reads back as 0 — remembering *that* would
make `display-black-off` "restore" the screen to black. As a side effect, the
repeat call skips the DDC read entirely, which is the slow and unreliable half
of the operation. Rows for displays outside the selector are kept rather than
overwritten, so blanking the internal panel after the external one does not
forget how to restore the external one.

### Restoring resolves by display UUID, not by the number in the row

A saved row carries three ids: the display UUID it is matched on, the
CGDirectDisplayID, and the backend-local id the write goes through (the `m1ddc`
display number, or the `brightness -l` index). The backend-local id is
*positional*, so unplugging one of two monitors, docking, or opening the lid
while the screen is black renumbers it underneath the rows that were written
before. The CGDirectDisplayID was the key until the UUID was added. It is not
guaranteed stable across a hotplug either, and this machine had parked rows
under ids that no attached display used.

So a row is matched on its UUID (`h-display-black-row-key`), and only a row
written before rows carried one, six fields instead of seven, falls back to
its CGDirectDisplayID. A row with a UUID never falls back to the id, because
another display may have inherited it; the one exception is a display whose
UUID cannot be read right now (no `m1ddc`), when the id is all there is.

`display-black-off` therefore re-resolves every row through
`h-display-black-attached`, a projection of `brightness-displays` down to
display id, backend and local id, taken once per call. Without it, monitor A's
remembered level gets written to monitor B and B's row finds no display at all,
which is the one failure that per-display storage exists to prevent.

The actual write is `h-display-black-restore-row`, shared by the saved walk and
the pending drain below so the two cannot drift.

### A display that is not there when the blackout ends

If a row's display is not attached, there is nothing to write to, and the level
does not come back on its own: DDC levels live in the monitor's own firmware, so
it is still floored when it is plugged back in. So the row is *parked* rather
than dropped: moved to `display_black_pending`, with a line on stderr naming
the display and the levels it could not set.

The same goes for a display that is attached but cannot be driven right now,
because one `m1ddc display list` that fails is enough to make every external
panel look like backend `none`. That row used to be dropped, which left the
panel floored with no record, and the next blackout then read the floor as the
level to come back to. For the same reason, `display-black-on` never lets one
such pass overwrite the backend a row was blanked under. Gamma-only rows,
saved with backend `none`, floored nothing and are owed nothing, so they are
never parked and are dropped from the pending list on its next drain.

    display_black_pending_get          # what is still owed, same TSV

`display-black-off` drains it first, before the blackout it was actually asked
to end: any parked row whose display is attached now is restored and forgotten.
That drain ignores the selector, because a parked row is an unpaid debt rather
than part of the blackout being ended.

`display-black-on` reads it too. A parked row is a genuine pre-blank level, and
a better source than a fresh reading would be. The display it belongs to is
still floored from last time, so reading it would produce exactly the zero that
`h-display-black-level-usable` exists to refuse. A saved row wins where both
exist, being the more recent blanking, and a parked row is dropped once its
display is tracked in `display_black_saved` again.

It is a second key rather than a flag inside `display_black_saved` because that
key doubles as `display-black-p`, and `blackout-lock.lua` reads it raw over
redis to decide whether to re-arm the keyboard lock after a Hammerspoon reload.
A row that could never be cleared would keep arming that lock in front of a lit
screen. Nothing is blanked on a display that is not there, so pending rows do
not count.

### Restoring a subset

Restoring a subset works: `display-black-off internal` un-blanks the laptop and
leaves the monitor black. That needs a little care, because `hs.screen.restoreGamma()`
is global — so anything still meant to be blanked has its gamma re-applied
afterwards. Whether a display was gamma'd is the last field of the saved state.

### Keeping it blank

A one-shot blackout does not stay. macOS restores gamma and brightness on wake,
on a display reconfiguration, and whenever a DDC write is lost, so the screen
quietly comes back. Every function above therefore has a `-loop` version, with
the suffix last:

    lo_s=30 display-black-on-all-loop     # blank now, re-assert every 30s
    display-black-off-all-loop            # stop the loop, restore the levels
    display-black-toggle-all-loop
    display-black-loop-p                  # is the loop running?

`lo_s` is the interval in seconds; the default is in
[agfi:display-black-on-loop]. It is read when the loop is started, so changing
it means restarting: `display-black-on-loop` kills any existing loop first, and
there is only ever one.

The loop is a background subshell whose argv is marked `DBLACK_LOOP_MARKER`
(`awaysh-bnamed`, so it runs in the brish garden and outlives the terminal that
started it), and stopping it is `kill-marker`, a short wait, then a final
`display-black-off`. The wait is not ceremony: `kill-marker` goes through
`kill-withchildren`, so the loop's own children do die with it, but a
grandchild spawned while it was enumerating can outlive the kill and an
iteration killed midway may still be holding a slow DDC write. Either one
lands *after* the restore, re-blanking the screen or writing a blanked reading
over the remembered levels, so the teardown waits for `display-black-loop-p` to
go quiet rather than trusting the kill. A kill that worked leaves on the first
check.
See the mark-me pattern in `PE/Zsh.org`. To check on it or kill it by hand:

    pgrep -f DBLACK_LOOP_MARKER     # pids only
    kill-marker DBLACK_LOOP_MARKER

Not `pgrep -fl`. `mark-me` rewrites the loop's argv in place, and what `-l`
then prints for it runs on into the process's environment, credentials
included.

A display plugged in while the loop is running gets blanked on the next tick,
and raising the built-in panel's brightness by hand is undone within `lo_s`
seconds. An external panel's own brightness, changed by hand, is floored again
within `display_black_full_s` (60) seconds; its image stays black meanwhile.

### Why the loop does not run `brightness` and `m1ddc` every time

Every start of a program that asks macOS about displays leaves one mach port
behind in WindowServer, and nothing frees it until the user logs out. Measured
on macOS 27.3.1 (26C91), scion, 2026-12-31, 40 starts each:

    m1ddc display list detailed                          +42 ports
    brightness -l                                        +42
    a C program that only calls CGGetOnlineDisplayList   +41
    the same program without that call                    -6
    hs -c (talks to the running Hammerspoon)              +3, the idle rate

So it is macOS's bug, and not one in either tool. The loop used to start three
such programs every 5 seconds. The kernel kills a process at about 300,000
ports, and killing WindowServer logs the user out. That happened on mb2 on
2026-12-31, at 305,834 ports.

The loop therefore does its frequent check inside the running Hammerspoon
(`h-display-black-hold`), which starts no such program, and falls back to a full
`display-black-on` only for the cases listed in `h-display-black-loop`: with
just a built-in panel, that is once at the start; with an external one, once
every `display_black_full_s` seconds. To watch the count:

    top -l 1 -pid $(pgrep -x WindowServer) -stats pid,ports

`brightness-auto-loop` still starts these tools on every cycle, so do not leave
it running for days.

### Why a remembered level is never zero

`display-black-on` prefers a level it already remembers over a fresh reading,
which is what lets the loop re-assert a blackout every few seconds without
forgetting where the brightness started: a blanked display reads back as 0, and
remembering *that* would make `display-black-off` "restore" the screen to black.

The same trap reaches past the loop, though. `display-black-off` deletes the
remembered row when it restores, so a blackout started again straight after one
ends finds nothing remembered and falls through to a fresh reading, taken
while the restore it just issued has not landed, because DDC writes are slow.
Pressing F1 again right after F2 hits that window exactly, and each round of
on-off ratchets the level down a little further. That was a real bug, and it is
why `h-display-black-level-usable` refuses to remember a reading of zero in any
of its spellings.

Two more things close the same window from either side. A reading just above
zero is the same restore caught a moment later, so a fresh reading below
`display_black_restore_floor_*` is refused too. And `display-black-on` now reads
every level of every display it is about to blank *before* flooring any of
them. Floored first, the contrast read came straight after the luminance write,
inside m1ddc's wait for the panel, where it fails or reads 0.

A refused or failed reading falls back to the display's **last-good level**:
the latest reading `h-display-level-dispatch` handed back while nothing was
blanked, which is every hyper+F1/F2 and hyper+ctrl+F1/F2 press, plus every
level a restore put back from a remembered one. It is one redis key per display
and family, `display_level_last_good:<UUID>:<brightness|contrast>`, holding the
level and when it was read. Only when there is no last-good level either does
the row record `-` (unknown).

### An unknown level is not "leave it alone"

`display-black-off` used to skip a row whose level was `-`, on the grounds that
the worst case was then a brightness that did not change rather than one that
walks towards black. That reasoning does not survive contact with an external
panel.

A row exists *only* because `display-black-on` floored that display. So `-` never
means "this display was left alone"; it means "we floored it and lost the
reading". Skipping the write leaves a built-in backlight off, or an external
panel at DDC luminance 0 with contrast 0: an image that is technically back,
because gamma was restored, on a washed-out screen with nothing on it to say
why. `brightness-set 1.0` does not fix that one, because brightness is not the
axis that moved. This was observed in the wild, not theorised: a blackout ended
leaving contrast pinned at `0.000000`, and the F1-straight-after-F2 window above
is enough to produce it.

So an unknown level lands, in order, on the display's last-good level, then on
a configured fallback (`display_black_fallback_brightness`,
`display_black_fallback_contrast`). Whatever it lands on is raised to at least
`display_black_restore_floor_*`, so a restore can never leave a panel looking
as if the blackout had not ended.

The fixed fallback used to be the whole story, and it is what "contrast comes
back high" was: anything that lost the pre-blank reading put contrast back at
the fallback rather than where it had been. The DDC log names the path when it
happens again.

Two guards keep that safe. It applies only when the *saved* backend is not
`none` — a gamma-only row floored nothing, so it is left strictly alone — and
contrast only when both the saved and the current backend are `ddc`. That is why
`h-display-black-restore-row` takes both backends: the saved one says what was
floored and therefore what is owed, the current one says how to pay, and they
disagree whenever `m1ddc` appeared or went away in between.

### Waking always ends it

Sleep does not stop the loop, it freezes it. Without help you would wake to a
black panel, re-blacked every `lo_s` seconds, at a login screen where the
brightness keys can no longer win — and the way to get there is ordinary:
blank the screen, then close the lid.

Closing the lid sleeps the machine no matter what we assert. That is the
clamshell path, and `caffeinate` only creates idle-sleep assertions; see
`caffeinate.md`. With only the built-in panel attached, blanking it before
shutting the lid therefore gains nothing and costs the wake.

So `h-blackout-release` ends the blackout, and is called from two deliberately
independent places:

- `h-hook-wake`, fired by `hammerspoon/core/power-watcher.lua` on
  `systemDidWake` and `screensDidWake`.
- `h-hook-unlock`, fired by the Swift `lock-watcher` — no Hammerspoon involved,
  so a config that failed to load still leaves a usable screen.

It returns immediately when nothing is blanked, which matters because it runs on
every wake and every unlock and `display-black-off` always calls out to
Hammerspoon. When nothing is blanked it still releases the `blackout` caffeinate
key, since that key can outlive its blackout when the garden restarts.

The reverse order was always safe: with the lid already shut, `brightness -l`
does not report the built-in panel at all, so `-all` cannot blank it.

### hyper+shift+F1 / F2

`brightness-off` and `brightness-on` in `zshlang/auto-load/others/power.zsh` call
`display-black-on` / `display-black-off` and pass a selector straight through, so
they keep their `caffeinate-on` behaviour — blank the screen, leave the machine
running.

The bindings in `hammerspoon/core/window-media-bindings.lua` use the `-all`
forms. Blanking only the main display leaves the other screen lit, which defeats
the point with the lid open.

They also use the `-loop` forms — `brightness-off-all-loop` and
`brightness-on-all-loop` — so F1 starts the keep-blank loop and F2 stops it and
restores. `brightness-off-loop` keeps the `caffeinate-on` of its one-shot
sibling, which is the reason the keys go through `power.zsh` at all rather than
calling `display-black-on-all-loop` directly.

That assertion is held under the key `blackout` and released by F2, so it cannot
switch off a `caffeinate-on` something else is relying on, and it no longer
outlives the blackout the way it used to. See `caffeinate.md`.

F1 also locks the keyboard. A black screen on its own is not a safe one: the
focused window still has focus, so a brushed key types into it unseen, and the
hardware brightness keys undo the blackout from the inside. So while the screen
is black, `hammerspoon/core/blackout-lock.lua` swallows every key, and by default
every click and scroll, with four exceptions — the hyper key itself, F2 with
shift under hyper, so the way out is exactly the way out it was, and
shift+cmd+F1 and cmd+F1 under hyper, which only make that way out stricter. The
knobs (`blackoutLockEnabled`, `blackoutLockMouse`,
`blackoutLockScreenAfterSeconds`),
the shell interface and the limits are in `hammerspoon/docs/hammerspoon.md`
under "Blackout keyboard lock". The one worth repeating here is Secure Input: a
password field or the login screen hides keystrokes from event taps, so the lock
cannot block typing there.

A blackout that has been up for more than an hour is one nobody is watching, so
F2 then locks the macOS session before it restores the display — whoever ends
it meets the login screen, not the desktop. hyper+shift+cmd+F1 starts a blackout
that does the same regardless of age, for when you want the lock now, and
pressed during a blackout already up it marks that one instead — so you can
decide to lock after the screen has gone dark, without ending it and starting
again. It only ever goes that way: nothing turns a marked blackout back into a
relaxed one short of ending it. The choice belongs to whoever starts the black,
not whoever ends it, because the hand that presses F2 later may not be yours.
Both end through `blackoutRestore` in Hammerspoon, and both survive a
Hammerspoon reload — the start time and the
lock-first mark are kept in redis while the screen is black. A bare
`display-black-off` or `brightness-on-all-loop` from a shell restores the
display without locking the session, because a shell restore is the owner
acting from ssh, not a hand at the keyboard.

The lock can never outlive the black. `display-black-off` calls `blackoutLockOff`
and `blackoutEnded` over `hammerspoon -c` immediately after its unconditional
gamma restore, and it is the single point every unblack path reaches — F2,
`h-hook-wake`, `h-hook-unlock` from the Swift lock-watcher, or the function run
bare from another machine. Two calls because they are two events: the first
gives the keyboard back, the second forgets the blackout, and only the second
may clear the lock-first mark. The
wake watcher releases it independently as well, and past
`blackoutLockMaxSeconds` it ends on its own as a last resort — locking the
session first, then restoring, so the worst case is a login screen and never a
live keyboard on an unlocked desktop behind a black screen. Whichever way the
screen comes back, the keyboard comes back with it.

### If a screen is ever left black

`display-black-off` restores gamma unconditionally, before it looks at any saved
state, so running it blind is the fix. Failing that, from another machine or
blind-typed:

    hs -c 'hs.screen.restoreGamma()'

Unplugging and replugging the monitor also resets the gamma table.

## DDC reads are unreliable; writes are not

Roughly one read in thirteen came back corrupt on the setup this was written
against — a 27" 4K panel behind a USB-C hub. Pinned at 50, `m1ddc get luminance`
returned `-7` three times in forty tries, and **exited 0 every time**, so the
exit code is no help. The value being out of range is the only signal there is.

`h-m1ddc-get` therefore range-checks each reading and re-reads up to
`brightness_ddc_retries` times; every rejected reading is in the DDC log.

Writes never misbehaved. m1ddc's own `chg` is a different matter, though this
section used to say otherwise. `brightness-inc-ddc` used `chg luminance`
because it looked like one round trip instead of two, with its read done
inside m1ddc, and because forty consecutive +1/-1 pairs landed back on exactly
50. But m1ddc 1.2.0's `chg` makes the same read as `get`: it takes the current
and maximum values from one 12-byte reply as signed bytes, with no checksum,
then writes current+delta clamped to that reply's own maximum. So a corrupt
reply is written straight back to the panel (a `-7` becomes 0, a garbled one
anything up to the maximum), and nothing above m1ddc can see it. One clean
run of forty misses a one-in-thirteen fault about 4% of the time, so it never
showed this was safe.

Both inc leaves now go through `h-ddc-level-inc`: a validated, retried read,
then an absolute `set`, both inside one hold of the display's lock. It is the
same bus cost, one read and one write, in two m1ddc processes instead of one.

Do not assume a different monitor, cable or hub behaves the same; DDC/CI over
cheap hubs and HDMI adapters is where this class of tool usually fails. Some
monitors also ship with DDC/CI switched off in their OSD menu.

## Concurrent DDC access, and the lock

This section used to say that a held key "lands a step or two short" and that it
"does not matter much for a brightness key, which only has to ramp in the right
direction". Both halves were wrong, and measuring them is what found the bug.

The bindings fired `awaysh-fast brightness-dec` on every key repeat, and
`awaysh1` is `( insubshell-eval "$cmd" &| ) &|` — doubly detached, with no
serialisation of any kind. A repeat arrives roughly every 30ms and one m1ddc
round trip costs 200–380ms here, so a held key ran about ten overlapping
read-modify-write cycles at once — and `chg` is a read-modify-write m1ddc
performs internally. Ten at once, measured:

    parallel, unlocked    0.99 -> 1.00    ten decrements, one step BRIGHTER
    sequential            0.99 -> 0.91    eight of ten landed

Not a step or two short: arbitrary, and able to move the level the opposite way
from the key being pressed. It is also the honest explanation for "the
brightness keys sometimes do nothing".

It was never only the keys. Four writers reach the same bus independently — the
key repeat, `display-black-on-loop`'s re-assert every `lo_s` seconds,
`brightness-auto-loop`'s 3-second cycle, and `display-black-off`'s restore —
and none of them took a lock, so any two that overlapped could corrupt each
other. The blackout loop racing the restore is the same shape as "why a
remembered level is never zero" above, one layer down.

So every per-panel DDC access now goes through `h-m1ddc`, which holds a
per-display `zsystem flock` (`h-ddc-lock-do`). With it, ten racing decrements
land ten of ten.

`zsystem flock` rather than redis because the lock must be released when its
holder dies, which a file descriptor does for free and a redis key with a TTL
cannot: too short an expiry silently restores the two-writer bug, too long
wedges the brightness keys until it lapses. It is built into zsh, so unlike
`flock(1)` — homebrew-only on darwin — it can never be the missing dependency.
`m1ddc display list` stays outside the lock, and not because it takes no
display number to key one on: it does not touch the bus at all. Measured at
36-66ms against 180-380ms for a real DDC round trip, it is CoreDisplay and
IOKit metadata — display numbers, IDs, product names — read from the window
server. Locking it would add contention and buy nothing.

Worth knowing while you are here: `h-brightness-select` costs ~75ms and runs
uncached on every brightness operation, so each coalesced flush pays it once.
Caching would mean invalidating on display reconfiguration and on wake, which
is a staleness problem in exchange for about a tenth of a flush. Left alone.

A lock on its own would turn a one-second key hold into twenty seconds of
queue, at ~600ms per locked `chg`, so the presses are coalesced at the source
as well.

## The DDC log

Every DDC write is logged, one line each, to `$ddc_log_file` (empty disables
it; `$ddc_log_max_kb` caps it, past which it is cut to its newer half). A line
carries the time, the pid, the m1ddc arguments, the value m1ddc reports having
written, its exit code, and the first few real callers:

    2026-01-01 12:00:00 pid=123 display=2 set contrast 51 -> '51' exit=0 [h-display-black-restore-row<display-black-off<...]

It exists because "contrast came back high" had no witness: four paths write
contrast and nothing recorded which one had. The callers separate a blackout
restore from a key press from a loop iteration. A line identical to the
previous one for the same display and attribute is skipped, so the blackout
loop's re-assert every few seconds is logged once per run, not once per tick.
`blackoutNativeRelease` in `hammerspoon/core/blackout-lock.lua` writes the same
shape, tagged `hs`, when it restores levels without the garden.

    tail -f ~/logs/ddc.log

## The level band

hyper+F1/F2 (brightness) and hyper+ctrl+F1/F2 (contrast) put an alert-v2 band on
every screen showing where the level is heading. The coalescing above had to be
written regardless, and once Hammerspoon is accumulating the delta it may as
well say what it did.

Everything in this section is written in terms of brightness because that is
where it was measured, but it is one implementation: `levelStepperNew` in
`hammerspoon/core/level-stepper.lua`, instantiated once per axis. Contrast rides
the same DDC bus under the same lock, so it gets the same accumulator, the same
trust window, the same clamp and the same band, with `contrast-inc` /
`contrast-get` in place of the brightness pair.

The dispatch keeps exactly one garden call in flight. Presses arriving during a
flight accumulate and leave as a single larger delta, so the total always
matches what was pressed while the number of DDC round trips stays proportional
to time rather than to keystrokes. Ten presses measured as two calls — an
immediate `brightness-inc -0.0100`, then `brightness-inc -0.0900` for the other
nine — landing exactly -0.10. Five presses, measured with the deltas logged:
`-0.0100` then `-0.0400`, and the panel moved exactly -0.05.

The call is `brightness-inc <delta> ; brightness-get`, so the reply carries the
new level and the band never needs a read of its own.

What the band shows is the *target*, not the last reading: the reading, plus
the delta of the call in flight, plus everything pressed since it left. Showing
the reading alone was wrong in a way that was visible — a reply only ever
confirms the delta it carried, so mid-hold the band jumped back up as a reply
landed and then down again on the next flush. Held as a target it is stable
across the whole burst, and it is the number you actually want: where the panel
will be when it stops moving, about 600ms behind the press.

While anything is still outstanding the row ends in `↓` or `↑`. That cue cannot
be the ellipsis, which already means "no reading worth trusting", and it cannot
be a region of the bar either: at 20 cells one cell is 5%, so the one to three
steps typically outstanding would not move a single cell.

The reading is trusted only for `hyper_brightness_trust_seconds`, matched to
`brightness-auto-loop`'s cycle as the fastest of the other writers. Past that
the band shows an ellipsis instead of a number, because being briefly
uninformative beats being briefly wrong, and the monitor's own
buttons cannot be observed at all. So the first press of a burst may show `…`
for one frame; the arrow still appears beside it, so a press is visibly doing
something even when the level is not ours to report. A failed call drops the
reading rather than keeping it, since a failure says nothing about whether its
write landed.

The accumulator is clamped so that the target stays inside 0..1. Without it,
holding the key past either end would run it off to -0.5 while the panel sat at
0, and the first press back up would need forty more before anything moved. It
clamps against the first display, which is exact for one panel and the best a
single scalar accumulator can do for several.

The clamp has to ask the same trust question the band does, and for a while it
did not: it tested only that a reading existed. At the top of the range that
was enough to swallow the keypress — the clamp took the whole delta, so there
was nothing left to send — while the band, applying the trust window, refused
to show the same reading. And since the read travelled as the tail of a write,
suppressing the write suppressed the refresh that would have resolved the
staleness. The result was a band stuck on `…` that never recovered, because
every further press clamped to nothing in exactly the same way. Both halves are
fixed: one trust test serves the band and the clamp, and a step with no delta
left to send still issues the bare `brightness-get`, because the band has to be
told where the panel is whether or not it moved.

That the band's lifetime is shorter than the trust window is why this only ever
showed up at the rail. Anywhere else a press has a delta to send, so the read
comes along with it and the reading is fresh again before the band expires.

The band is raised with `peek = false`. Holding hyper normally fades every
alert band to a whisper so it stops covering whatever you are about to act on —
but these keys deliberately leave hyper entered so the level can be stepped
repeatedly, which meant the peek faded the one band the keypress exists to
show. See "Bands that must not fade" in `hammerspoon/docs/hammerspoon.md`.

The knobs are globals, one set per axis, seeded at load and read again on every
press so a console edit takes effect on the next keystroke rather than on the
next reload:

    hyper_brightness_step           hyper_contrast_step           0.01
    hyper_brightness_band_seconds   hyper_contrast_band_seconds   1.5
    hyper_brightness_bar_cells      hyper_contrast_bar_cells      20
    hyper_brightness_trust_seconds  hyper_contrast_trust_seconds  3

The defaults live in `hammerspoon/core/level-stepper.lua`; the two instances are
constructed in `hammerspoon/core/window-media-bindings.lua`.

## Install

`m1ddc` is in `setup/brewables_mac`. To add it to a machine that lacks it:

    ensure-dep-m1ddc                # zshlang/basic/deps.zsh
    brew install m1ddc              # the same thing, by hand

Deliberately *not* auto-installed from `brightness-displays`: that function runs
on every brightness key repeat and on `brightness-auto-loop`'s 3-second cycle,
which is no place for a `brew install`. Without it, external panels simply
report backend `none`.

## Remember

After editing any of this, run `brishz-restart`. BrishGarden holds persistent
shells, so the Hammerspoon bindings keep running the old code until it does.
