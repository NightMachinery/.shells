# Hammerspoon

`~/.hammerspoon/init.lua` is a symlink to `~/scripts/hammerspoon/boot.lua`.
The boot file only sets up Lua/Hammerspoon dependencies and then loads an
ordered module list, mostly from `~/scripts/hammerspoon/core/`.

`core/ipc-fix.lua` is loaded before all of them, by an explicit `dofile` right
after `require "hs.ipc"` — see the ipc print recursion section below for why it
has to sit exactly there.

The explicit core load order is:

- `helpers.lua`
- `screens.lua`
- `modal-mode.lua`
- `alert/state.lua`, `alert/colors.lua`, `alert/markup.lua`,
  `alert/layout.lua`, `alert/render.lua`, `alert/api.lua`
- `agent-banner.lua`
- `redis.lua`
- `wifi-watcher.lua`
- `hyper-mode.lua`
- `blackout-lock.lua`
- `purple-mode.lua`
- `mouse.lua`
- `input-language.lua`
- `popclick.lua`
- `system-keys.lua`
- `chooser-search.lua`, `choosers.lua`
- `app-hotkeys/config.lua`, `app-hotkeys/main.lua`, `app-hotkeys/bindings.lua`
- `window-media-bindings.lua`
- `stt.lua`
- `fim.lua`
- `reload.lua`

`reload.lua` loads every Lua file in `~/scripts/hammerspoon/auto-load/` in
alphabetical order after the core modules are ready.

Put core features in `core/` and add them to the explicit list in `boot.lua`.
Put app-specific add-ons that can run after all core modules in `auto-load/`.

`auto-load/brave-shortcuts.lua` binds Cmd+. to Omni Prompt (tabs, bookmarks, and history),
Cmd+/ to New Tab, and Cmd+Shift+/ to native Tab Search while Brave is
frontmost. Omni variants configure their own hotkeys, sources, and query features
in the private browser settings file; Cmd+, is a bookmarks-only variant. See
[Brave shortcuts](brave-shortcuts.md) for behavior and console helpers.

## App hotkeys

The app hotkeys live in `core/app-hotkeys/`, as three files loaded in this
order:

- `config.lua`: every knob below, with its default and what each value does.
  It is the one place the defaults are set. A knob set from the console
  (`hs -c 'hide_return_policy = "summoner"'`) takes effect at once and lasts
  until the next reload.
- `main.lua`: the engine: `appHotkey`, `getApp`, the hide and its return,
  the floating-window check, the timing lines, and hyper+d.
- `bindings.lua`: which key brings which app, as `appHotkey{...}` calls,
  plus hyper+; and hyper+shift+;.

Boolean knobs end in `_p`, after the Lisp convention.

`appHotkey` accepts either one app name/bundle ID or a dense ordered array of
them. On each press it uses `getApp` to try the candidates in order and picks
the first running one that has a focused window, main window, or enumerated
window. If no running candidate has one, it falls back to the first running
candidate. This skips background mpv processes without windows. A focused or
main window is sufficient because `allWindows()` can omit a fullscreen window in
another Space. Measured on 2026-10-31, Brave returned no enumerated windows but
did return both its focused and main window, which made Hyper+/ silently skip it
before this check was corrected.

Even the focused and main window queries occasionally miss a fullscreen window in
another Space. On 2026-11-09 Hyper+K went to a windowless Preview instead of a
fullscreen sioyek, while the same queries found sioyek's window on every one of
30 tries a minute later. The fallback used to be the *last* running candidate,
which turned that miss into a switch to an empty app; the *first* running one
lands on the app you most likely meant. Each press that passes over a running
candidate logs an `appHotkey: skipped ...` or `appHotkey: no candidate has a
window ...` line to the console.

The selected app toggles: frontmost apps hide, while other running apps activate.
If no candidate qualifies, the key does nothing and never launches one.
Bundle IDs keep `getApp`'s direct `applicationsForBundleID` lookup, avoiding a
walk through every running process. The Telegram binding prefers Purple
Telegram and falls back to standard Telegram.

An app started from a shell by its executable reports no bundle ID, so that
lookup misses it: mpv run as `mpv file` (or Homebrew's `/opt/homebrew/bin/mpv`)
was running while hyper+m skipped `io.mpv` and activated the next app in its
list. `getApp` then asks `bundlelessApps`, which files each running app
without a bundle ID under the ID its bundle's `Info.plist` names, newest
activation first. It is kept by an application watcher, and seeded at load
from the windows on screen, the frontmost app, and `lsappinfo list` run in its
own process (30 ms), whose entries with `bundleID=[ NULL ]` and
`type="Foreground"` are the apps wanted; so nothing walks every app inside
Hammerspoon. The `lsappinfo` seed is what finds an mpv playing fullscreen in a
Space that is not showing: without it, every reload left hyper+m going to
Paseo until mpv had been activated once. The watcher can also hand over no app
for such an app (Hammerspoon logs "Unable to fetch NSRunningApplication for
pid"), and then the frontmost app is filed instead. Only regular apps (`kind()` 1, with a Dock icon) are taken:
an mpv playing audio alone has no window and runs as an accessory app
(`kind()` 0), so hyper+m passes it over for the mpv showing a video.

Every press prints one console line, so a slow switch can be traced to where
the time went: `appHotkey: <app>: activated N ms after the handler started
(handler M ms; K ms after hyper went down (entering took E: keys A, entered()
B))`, or `no activation within 1 s`. A press that hides prints `returning to
<app>` and then `hidden N ms after the handler started, once <app> had
activated`.
`appSwitchWatcher`, an `hs.application.watcher`, finishes the line when macOS
reports the activation; `mode.down` in `modal-mode.lua` and
`hyper_modality:entered` record the hyper timestamps. Measured 2026-09-30:
handlers take 4 to 10 ms, macOS reports the activation 4.5 to 12 ms after the
handler starts, and entering hyper mode takes 10.5 ms (4.4 ms enabling its 71
keys, 6.1 ms in `entered()`), which only delays a key pressed within that time
of hyper.

How the app comes forward is set by `app_hotkey_activate_via_ax_p` in
`core/app-hotkeys/config.lua`. With `false`, the hotkey calls `app:unhide()` if the app is
hidden, since the second press of a hotkey hides its app, and then `app:_bringtofront(false)`,
the call `hs.application:activate()` itself ends with
(`SetFrontProcessWithOptions`, front window only). With `true` it calls
`activate()` as it is, which first asks the target app over Accessibility for
its focused window and makes it main: 3 to 8 ms of round trips to an app that
answers promptly, and unbounded for one that does not. Set it to `true` there,
or from the console, if an app with several windows,
on several spaces say, ever comes forward with the wrong one.

The fast path calls `unhide()` only when the app is hidden (`isHidden()`,
which asks the app nothing), and `app_hotkey_activate_via_ax_apps`, in the
same file, lists bundle ids that always take the `activate()` path; it holds
only Brave. Both come from one fault. With Brave's window fullscreen in its
own Space and Brave brought forward from another fullscreen Space, Brave was
frontmost but its browser window did not get the keyboard: Cmd+2 and Brave's
other shortcuts went nowhere, while Hammerspoon's own Brave hotkeys
(system-wide) still worked. Measured 2026-11-09 by sending Cmd+2 after each
switch and reading the active tab over AppleScript, from a working Brave each
time:

- Visible Brave: `unhide()` before either `_bringtofront(false)` or
  `activate()` broke it, 5 out of 5. Either call without it worked:
  `_bringtofront(false)` 3 out of 3, `activate()` 6 out of 6.
- Hidden Brave: `_bringtofront(false)` broke it, 4 out of 4, with or without
  `unhide()` first; `activate()` worked, 4 out of 4.

`unhide()` on a visible app was assumed to be a no-op, and the fast path
called it on every switch, so every hyper+/ broke Brave. Which window gets the
keyboard instead is not known (macOS does not expose the key window); Brave
fullscreen has two extra windows, a 72 px tab strip and toolbar and a 24 px
strip at layer 26.

The state then sticks: `activate()`, `hs.window:focus()` and `AXRaise` did not
clear it. Taking focus away and giving it back within Brave's Space did, every
time: an `hs.chooser` shown and cancelled, which is what Cmd+. (Omni) and
Escape does by hand. Restarting Brave also clears it. Other Chromium browsers
may behave the same; they were not tested, so they are not listed.

Hyper's Secure Input workaround temporarily unfocuses the current control.
`core/hyper-focus-restore.lua` first records its process and native focused
window, refusing missing or conflicting window identity before touching focus.
Release requests restoration only while the same app and window own focus.
Known temporary focus borrowers in `recentAppsTransient`, such as clipboard
managers, are allowed while the original app's own focused window still matches.
App/window switch requests cancel restoration immediately, including while
macOS is still activating the requested target. The legacy
`prevFocusedElement = nil` cancellation used by mouse bindings still works.

A failed unfocus keeps the validated restoration token: a timed-out write may
still take effect. Release makes at most one guarded compensating request and
consumes the token even if restoration fails, with no delayed retries. Error
results remain available as `lastUnfocusError` and `lastRestoreError` on
`HyperFocusRestore`. Every queried AX element has a 0.15-second timeout.
`lua tests/hyper-focus-restore.lua` covers ownership changes, pending activation,
Chromium focus proxies, temporary focus borrowers, missing or conflicting
identity, invalid elements, and failed AX writes with or without an effect.
This guard leaves the app activation policy unchanged.

Unknown ownership leaves the control untouched, so Secure Input can remain on
and block Hyper keys that have no additional modifier. An intentional switch
leaves the old control unfocused instead of pulling focus back. Switch paths
outside the guarded app/window helpers rely on the release-time ownership check.

The second press of a hotkey hides its app and returns you to the app you were
in before. Left to itself, macOS activates an app of its own choosing when the
frontmost app hides: hyper+x, hyper+k, hyper+k landed in Telegram rather than
Emacs. The "recent apps" list, `recentApps`, holds the apps activated most
recently, newest first, one entry per process, across every screen;
`recentAppsWatcher`, an `hs.application.watcher`, feeds it on every
activation, so it follows every switch whatever made it, and keeping it asks
no app anything (`hs.window.orderedWindows` asks every process through
Accessibility, and the "Handy Web Content" processes take 1.5 s each to
answer; see `axLatencyReport`). A hide chooses its target per screen (below),
and falls back to this list only when nothing else is on that screen. The
"transient apps" in `recentAppsTransient` never enter
it, since they take focus for a moment and give it back: Hammerspoon itself,
for its choosers; Maccy, whose popup is the hyper+v
passthrough key; and Handy, whose dictation overlay is cmd+'. A password
dialog such as sudo's askpass does enter it, and has quit by the next hide;
the entries behind it are why this is a list and not one app.

A hide returns you to the previous app *on the screen the hidden app was on*.
With one list for both monitors, hiding an app on the laptop could hand focus
to whatever had last been used on the monitor. So `recentAppsByScreen` keeps
the same kind of list per screen, keyed by display UUID. The screen
registry's `focus` event files the frontmost app under the screen of its own
front window, read from CoreGraphics' window list once focus has settled
after an activation, or after focus moved between two windows of one app. It
used to file under `hs.screen.mainScreen()`, which falls behind focus (see
"Where focus is" in `docs/multi-monitor.md`): Brave, brought forward on the
monitor, was filed under the laptop, so hyper+x, hyper+/, hyper+l, hyper+l
returned to Brave instead of Emacs. The screen a hide leaves is the one with
the hidden app's own front window. `screenReturnTarget(screen, pid)` picks
the target, in this order:

- the newest app filed under that screen that still has a normal window
  there. The on-screen window list leaves out windows in Spaces that are not
  showing, and hidden apps, so an app with no window on that screen is taken
  on its record when this screen is the one it was filed under last
  (`recentAppsLastScreen`) and:
  - it is hidden. It is unhidden, and its windows come back where they were.
    Hidden apps used to be passed over, as hidden on purpose, and hyper+x,
    hyper+l, hyper+/, hyper+l, hyper+l, hyper+x then went to Brave on the
    monitor, not to Telegram, the laptop's previous app, hidden by the second
    hyper+l (2026-10-03). The newest app on the screen wins, hidden or not.
  - or it is running and not hidden, and either the screen
    shows a native fullscreen Space (the frontmost app's focused window is
  fullscreen there, so the rest of the screen is in other Spaces) or the
  app's own focused window, asked over Accessibility, is on that screen and
  not minimized. The second case is a fullscreen Emacs while the screen
  shows the Space of the app being hidden: hyper+x, hyper+l, hyper+l used to
  return to kitty there, because only the first case existed (seen
  2026-10-03). When such an app also shows a window on the other screen, its
  window on this one is focused rather than the app, which would land on the
  other screen. Any other app with no window there is passed over, since it
  is an app whose windows are all closed or minimized, and activating it
  would show nothing;
- the frontmost normal window on that screen of any other app, for apps used
  before the last reload;
- the newest usable app anywhere, the old rule, when nothing else is on that
  screen, since focus has to go somewhere.

A window in the on-screen list belongs to an app that is running and not
hidden, so the first two rules ask an app over Accessibility only about the
one they settle on: for its windows (`Screens.entryWindow`) when its front
window is on the other screen, and in the fullscreen case whether it is
hidden. Checking for the fullscreen case costs two or three Accessibility queries
to the frontmost app, asked only when the first rule meets an app with no
window on the screen; `hs.spaces.spaceType` would answer too, but took 21 to
37 ms when measured on 2026-10-03. The last rule asks each candidate whether
it is hidden until one is not.

"Normal window" means CoreGraphics layer 0, visible, and no smaller than
`kMinNormalW` by `kMinNormalH` (`Screens.isNormalEntry`), read from `hs.window.list` rather than
Accessibility (see "Moving between screens" below). When the target's front
window is on the other screen, bringing the app forward would land there, so
its window on this screen is focused instead (`screenReturnFocus`), and an
app whose window cannot be fetched is passed over. Choosing reads the window
list once (its cost is under "Moving between screens" below; one choice took
12 ms on 2026-10-03, with only one screen on), and the press's "returning to"
line says which rule chose and how long it took. The target is
brought forward first, and the app is hidden only once the target's activation
arrives (`appHideWatcher`), or after a second if it never does: hiding the app
while it is still frontmost would let macOS choose again. In panel mode kitty
is never a target: the panel is summoned with hyper+z, not returned to. It
used to be taken on its record and shown again through `kittyPanelShow`, and
hyper+x, hyper+x then brought the panel up (2026-10-03). With no target the
app is simply hidden.

That per-screen rule is one value of the enum `hide_return_policy`:

- `screen`, the default: the rules above.
- `summoner`: the app you were in just before the one being hidden, on
  whichever screen, which is the app that brought you there (the last rule
  alone). hyper+x, hyper+/, hyper+l, hyper+l with Emacs and Telegram on the
  laptop and Brave on the monitor then lands in Brave, where `screen` lands
  in Emacs.

An unknown value prints a console line at each hide and acts as `screen`.

The kitty toggle's own hide returns the same way, from the screen of kitty's
panel or window. In panel mode it copies the
recent-apps lists at the press (`screenReturnSnapshot`), sends the hide, and
chooses the target from that copy once the hide has gone out
(`screenReturnTarget`'s `snap`): the hide is only sent once the key handler
returns, and choosing reads the window list and may ask apps over
Accessibility. Window mode still chooses before it hides, so the return
follows the hide as closely as it can.

Bringing an app forward raises its front window, and that can be a floating
one: Brave's Picture-in-Picture video floats above its browser windows, so
hyper+/ handed the keyboard to the video. So every activation this config
causes, an app hotkey's, a hide's return, or kitty's return, is marked
(`appCheckFloatingOnActivation`), and when it arrives `appFocusOffFloating`
checks the app's focused window. When that floats above CoreGraphics layer 0,
the app's front normal window is focused instead, and the console says whether
it took focus. The kitty panel floats on purpose and stays
(`appFloatingIntended`). A mark lapses after `kFloatingPendingSeconds`, so
clicking the video yourself later is left alone. A check does nothing once its
app is no longer frontmost, or once a newer switch has started
(`appFloatingSupersede`, which hyper+z and hyper+; call too): it would pull
you back to an app you had just left. `app_focus_skip_floating_p = false` turns
the check off, for every app.

The layer is the test. A Chromium PiP window calls itself an
`AXStandardWindow`, with the usual window buttons, so `isStandard()` passes it.
That is from AeroSpace's recorded Accessibility dumps of the Brave, Chrome and
Edge PiP windows, upstream; the first version of this check relied on
`isStandard()` and would never have fired. Its layer is 3 (Chromium maps its
floating z-order to `kCGFloatingWindowLevel`), and its title is localized and
spelled differently by each browser.

Dialogs are left alone. A sheet should be, since Accessibility treats it as a
child of its window and reports the parent as focused (unmeasured here). An
app-modal dialog sits at the modal-panel level while its app runs the modal
session (`NSModalPanelWindowLevel` in AppKit; what layer a real one reads at
here is unmeasured), so windows at or above `kModalPanelLayer` are left alone,
and so is any window whose subrole says it is a dialog, at any layer.

The check costs one Accessibility query to that app alone (its focused
window), after the activation rather than in the key handler. A window that
any earlier window-list read saw at layer 0 ends it there
(`Screens.layerOf`, which keeps every layer it has seen); anything else costs
one window-list read, and only a floating window pays for more.

Maccy places its hyper+v popup itself, and its own "Screen center" →
"Active screen" setting (`popupScreen` 0) puts it on the focused screen.
Until 2026-10-04 Hammerspoon overrode that setting: with 0 the popup had been
seen on the laptop while you worked on the monitor (2026-10-03), so
`maccy_popup_screens` kept `popupScreen` pointing at the focused screen's
index, rewriting it with `defaults write` at every load and focus change.
That also overwrote "Active screen" when picked in Maccy, at the next reload.
The code is retired to `disabled/maccy-popup-screen.lua`, whose header says
how to turn it back on and why each Maccy setting fell short then. Maccy is
sandboxed, so the first such write made macOS 14 ask whether Hammerspoon may
access data from other apps (seen 2026-10-03).

### Moving between screens: hyper+; and hyper+shift+;

hyper+; focuses the frontmost window on the next screen, and hyper+shift+;
moves the focused window to the next screen, scaled to keep its place, and
focuses it there. Screens are taken left to right and wrap, so with two it is a
toggle. Both move the pointer to the window too, because some of this config
follows the focused screen and some follows the pointer, and leaving the
pointer behind would send the next pointer-side action back. A short band on
the target screen names it. When the screen shows no normal window, hyper+;
looks for an app whose window is in another Space of that screen (a
fullscreen app, typically): first among the apps last used on that screen,
then among all recent apps, asking each over Accessibility where its focused
window is. Bringing that app forward switches the screen to its Space, and the
band names the app. Only when none is found does the pointer go there alone
with a band saying "no windows on" it: a screen with no window cannot take
focus, since macOS focuses windows, not screens. The fallback is
`screenFocusFallback` in `core/app-hotkeys/main.lua`, and every fallback press
logs a `focusNext:` console line. hyper+; used to be the Delta Chat / Excel app hotkey,
which is now hyper+y. The code is `Screens.focusNext` and
`Screens.moveWindowNext` in `core/screens.lua`; see `docs/multi-monitor.md`.
"The next screen" is counted from the focused screen, `Screens.focusedScreen()`,
read from the window list. It used to be `hs.screen.mainScreen()`, which lags
one focus change behind, so hyper+; kept switching to the screen it had just
left (see "Where focus is" in `docs/multi-monitor.md`).

In panel mode the kitty panel counts as a window of its screen, so hyper+;
from the other screen lands in kitty. The panel is not a normal window (it
sits above layer 0), so `Screens.focusNext` first offers the target screen to
`Screens.focusHandlers`, a table of functions that modules fill in; the first
to return a frame has taken the focus. `core/kitty-panel.lua` registers one
that focuses the panel's active window (`kittyPanelFocus`) when the panel is
on that screen (`kittyPanelEntry`).

hyper+z with the panel up on the other screen still moves it to the working
screen rather than focusing it where it is. That is deliberate, and was chosen
over focusing in place: hyper+z means "kitty here", and hyper+; is the key
that goes to the panel where it is.

The frontmost window on a screen comes from CoreGraphics' window list
(`hs.window.list`, wrapped as `Screens.windowStack`): every on-screen window,
front to back, with its owner's pid, bounds and layer, in 19 to 40 ms, asking
no app anything. Only the app whose window is picked is then asked for it. The
first version used `hs.window.orderedWindows()`, which asks every running app
over Accessibility (see "App hotkeys" above for what that costs).

A window in native fullscreen cannot be moved: its `AXPosition` is not
settable. The first version therefore did nothing at all on a fullscreen
Thunderbird and still showed its "moved" band (measured 2026-10-02 with a
runtime probe: the press arrived, the handler ran without error, and the
window had not moved). Now such a window leaves fullscreen, is moved once the
animation has settled, and goes fullscreen again on the new screen. Every move
is checked afterwards, since Hammerspoon ignores the result of every
Accessibility write. If the window has not moved, the band says "could not
move" instead of claiming it did, and a fullscreen window goes fullscreen again
where it was, so a failed move leaves it as it was found. A moved window must
still be on the new screen once it is fullscreen again, since macOS picks the
screen it goes fullscreen on. Hammerspoon 1.1.1's own frame setter switches
the app's `AXEnhancedUserInterface` off around every move (`-[HSwindow
setFrame:]` in its `HSuicore.m`), so nothing more is done about that attribute
here. An assistive app sets it on an app (Chromium's source names VoiceOver),
and the app reacts to it; Thunderbird had it on (2026-10-02), set by something
not yet identified. Only one move runs at a
time; a watchdog frees the key if a step of the fullscreen dance never calls
back, so a crash in the middle cannot leave every later press saying "still
moving a window".

Each step of the fullscreen dance waits for the animation to finish, not
just for `isFullScreen()` to change. During the animation the app shows a
still picture of the window on each screen involved, a window exactly the
screen's size, and cutting the animation short (the first version moved as
soon as the flag flipped) left one of those behind for good: an AXUnknown
window with no close button that stays until the app quits. `whenSettled`
therefore waits until the flag has changed, the frame has held still, and
none of the app's new full-screen-sized windows is left. One second after a
move, any leftover is moved far off screen (`Screens.parkStandIns`, also
callable from the console for older ones), since nothing outside the app can
close it. The success line in the console ends with the milliseconds each
step took since the press, which is where to look when a move feels slow. A
move out of and back into fullscreen is two macOS animations, which no
setting found so far shortens; see `docs/multi-monitor.md`.

Windows that have to move some other way register in `Screens.moveHandlers`.
The kitty panel is one: kitty keeps its own record of the panel's screen and
lays the panel out there again at its next re-layout, so an Accessibility move
would be undone. hyper+shift+; on the panel therefore moves it through kitty
(`kittyPanelMoveTo`, see "kitty: hyper+z").

#### mpv: moved into the other screen's Space

mpv would not move at all, windowed or fullscreen (five presses on
2026-10-03, each "could not move mpv (it is fullscreen again where it
was)"). Measured on a separate test mpv playing a generated test pattern,
in 0.37 (the one in use, with its config) and 0.41:

- mpv takes a new size over Accessibility but keeps every position inside
  the screen it is on: `x` stops at the screen's right edge less the
  window's width, whatever is asked, and `y` is taken as given.
  `moveToScreen`, `setTopLeft` and a raw `AXPosition` write all stop there.
  (From the laptop to the monitor the plain move did work in later tests,
  so the clamp is not the whole story; the fallback below covers both.)
- Leaving fullscreen, mpv goes back to the windowed frame it last set
  itself, on whichever screen that was, so the fullscreen dance met a window
  that could not leave the old screen.
- `hs.spaces.moveWindowToSpace` into the other screen's desktop Space moves
  it: a window-server move that mpv is not asked about. mpv then goes
  fullscreen on the new screen, and comes back out onto it.

So when the Accessibility move leaves a window on its old screen,
`spaceMoveTo` moves it into the target screen's desktop Space (showing that Space first if a
fullscreen one covers it), waits until the window server lists it there, and
gives it the frame `moveToScreen` would have: left alone, it kept a frame
hanging off the screen's edge. The move call sometimes answers true and does
nothing right after the window has left fullscreen, so it is made again until
the window is listed in the Space; the console says when that took more than
one try. This applies to every app, since it presses nothing and asks the
app nothing; it has been measured on mpv only. Out of fullscreen, an app
named in `Screens.screenBoundApps` (only mpv so far) is first left to hold
still for `kDragSettleStill`, since mpv animates toward the frame it
remembers, rests there, and may then jump to another; the first version took
that rest for the end. Other apps are not made to wait, as the plain move
works for them.

After a Space move, the window is asked to go fullscreen again only once it
holds still, and asked once more (`kFullscreenTries`) if the first request is
lost. Asked straight away, while macOS was still showing the new Space, mpv
stayed windowed on the new screen (2026-10-04, "but it did not go fullscreen
again"). This retry has not yet been seen at work.

If the Space move does not take either, the window is dragged by the middle of
its frame (`dragTo`), as one by hand would: mpv drags its window by the video,
and a synthetic drag works once mpv is the active app. The drag refuses when
another window covers the grab point, runs on timers, and prints its grab and
drop points and where the window ended up. It is the last resort because it
proved unreliable: it moved the 0.41 test mpv, but not the user's 0.37 mpv.
Only listed apps get the drag, because a press in the middle of most windows
does something.

Measured through `Screens.moveWindowNext` with the 0.37 test mpv and the
user's config (2026-10-03, after the retry went in): six fullscreen moves,
alternating direction, all landed fullscreen on the target screen with no
drag, in about 2.3 to 2.7 s; one needed the second Space move. Windowed
moves: monitor to laptop by Space move in about 0.2 s, laptop to monitor by
the plain move. Before the retry, two of four moves to the laptop fell
through to the drag.

Dead ends, for the record:

- mpv's `screen` property, set at runtime over its IPC socket, does nothing
  (0.37 and 0.41).
- Its `geometry` property is applied at runtime in 0.41 (not 0.37), but only
  within the screen mpv is on.
- `fs-screen` and then `fullscreen=yes` does put mpv fullscreen on the given
  screen, but needs an IPC socket in every mpv, which mpv started from a shell
  does not have, and the window goes back to its old screen when it leaves
  fullscreen.
- The first synthetic drags "failed" only because the kitty panel was
  covering mpv and took them; hence the covering check.

The installed mpv is 0.37 (`/opt/homebrew/bin/mpv` is a hand-made link to
`/Applications/mpv.app`); Homebrew's 0.41 is installed but not linked. The
Space move needs neither changed.

## `hs` says Hammerspoon is not running after WindowServer died

When WindowServer is killed, macOS logs the user out, but tmux, the Brish garden
and the Paseo daemon survive. After the next login they are still outside the
new desktop session: `launchctl managername` prints `Background` instead of
`Aqua`, and macOS lists no running applications there. `hs` checked that list
first, showed a "Hammerspoon is not running" dialog and hung until it was
answered, although Hammerspoon was reachable.

Our fork's `hs` now tries Hammerspoon's message port before it asks (DroppedSpoon,
`extensions/ipc/cli/hs.m`). An installed app older than that fix can be bridged
with a separate build, without touching the signed app:

```zsh
clang -fmodules -fobjc-arc -O2 ~/code/misc/DroppedSpoon/extensions/ipc/cli/hs.m -ledit -o ~/.local/libexec/hs
ln -sfn ~/.local/libexec/hs ~/bin/hs
ln -sfn ~/.local/libexec/hs /opt/homebrew/bin/hs
```

After updating the app, point both links back to
`/Applications/DroppedSpoon.app/Contents/Frameworks/hs/hs`. `hs -a` never shows
the dialog; it exits with 75 when Hammerspoon is not running.

Other commands that need the desktop session, such as `lsappinfo front`, still
fail in those shells until the programs are restarted from the desktop.

## The ipc print recursion fix

`hs -c` used to wedge whenever anything printed to the Hammerspoon console
while the command was being handled. It spun until the client's receive
timeout: one measured run produced 39,984 warning lines and 4.6MB of output in
four seconds, and Hammerspoon has been seen to restart afterwards. The usual
trigger was lazy extension loading, since `-- Loading extension: pasteboard` is
a console print like any other, so the *first* `hs -c` that touched an
extension wedged and every later one was fine — which is exactly the shape that
makes it look like an intermittent fault rather than a bug.

The cause, in the installed `hs/ipc.lua` (1.1.1, identical to upstream master):

- `hs.ipc` replaces the global `print` (lines 65-87) with one that prints to
  the console and then mirrors the text to every registered CLI instance. It
  guards against re-entering itself with `module.print_inside(id)`, and when
  the guard trips it *reports* that with `log.w(...)`.
- `hs.logger` formats through `hs.printf`, which is `print(string.format(...))`
  (`_coresetup.lua:26`) — a global `print` lookup, so the warning re-enters the
  replacement while the guard counter is still raised, trips the guard, and
  warns again, without bound. The guard is what floods.
- A client's default console mode is the string `"none"` (line 373), which is
  truthy, so the mirroring branch runs for every `hs -c`, not only for `hs -C`.
  Only `-q` (line 384) skips it, and it must come before `-c`, since flag
  parsing stops at the first argument that is `--` or looks like a path.

Upstream issue: https://github.com/Hammerspoon/hammerspoon/issues/3872

`core/ipc-fix.lua` replaces the global `print` again, with a correct guard: a
depth counter, and a nested print goes straight to the console and stops there.
Nested output is still visible, it just never reaches the mirror, so it cannot
recurse — and the warning that was the fuel is never emitted at all. The
console write is a local `rawPrint` rebuilt on `hs._logmessage`, the same
primitive `_coresetup.lua` uses, so it never touches the global `print`.

It is loaded by an explicit `dofile` in `boot.lua` immediately after
`ipc = require "hs.ipc"`: it has to run after `hs.ipc` has replaced `print` and
before anything else in the config can print.

The whole patch is guarded. It applies only if `hs.ipc` really is loaded and
really has replaced `print`, and otherwise writes one line to the console
saying why it did not. `ipcFixApplied` says which happened:

```sh
hs -q -c 'return tostring(ipcFixApplied)'
```

The `"none"` default is deliberately left alone. That is upstream's bug, and
flipping it here would also change what `hs -i` shows in this config; the guard
fixes the hang without changing what anyone asked to see.

Scripted callers should still pass `-q` — [agfi:hammerspoon] does it for you —
since a mirrored console line lands in the middle of the output a caller is
parsing. It is no longer a hazard, just noise.

A separate trap, unrelated to the recursion: a function *defined* inside one
`hs -c` and *called* from a later one must not `print`. Each `hs -c` runs its
chunk in a per-instance environment whose `print` is bound to that CLI
instance (`ipc.lua:401`), and the instance is unregistered when the call
returns. A closure defined there keeps that `print`, so the next call that
reaches it fails with `ipc.lua:402: attempt to index a nil value` and aborts
whatever was running — which reads as a bug in the callee. Seen while stubbing
`blackoutChordBegin` from the shell for a test. Define such stubs without
`print`, or write to the console through `hs.printf`.

Stuck clients look like the cause of another intermittent fault. On 2026-09-30
about one `hs -c` in five hung until its timeout, for hours. Two `hs -q -c`
clients from 40 hours earlier were still waiting for replies, orphaned (their
parent zsh had been reparented to launchd). Once they were killed by PID, 60
calls in a row went through. So when `hs -c` starts stalling, list the clients
first:

```sh
ps -Ao pid,ppid,lstart,command | grep '[h]s -q -c'
```

An old one whose parent is gone, or is pid 1, is safe to kill. Wrap every
scripted call in a timeout (`gtimeout 4 hs -q -c ...`), so that a client of
yours cannot become the stuck one.

## Running zsh in the garden

`lua/pipe.lua` holds the clients, named `brishz_eval[_q][_bg]`. `_q` takes an
argument list instead of a command line, `_bg` does not wait. `brishz_eval_hs`
lives in `core/helpers.lua` instead, because it uses `hs.task`, and `pipe.lua`
is plain Lua over posix.

Both plain Lua and Hammerspoon now use `brishzgo`, with streaming enabled by
default. `_q` quotes an argument list; the string form sets `brishz_noquote=y`
to preserve shell code and named-session state. Both return the remote
command's exit status. Quoting no longer starts a separate zsh client.

- `brishz_eval(cmd, opts)` and `brishz_eval_q(argv, opts)` wait and return
  trimmed stdout, stderr and status. Plain Lua drains all three pipes
  concurrently, including binary stdin.
- `brishz_eval_bg` and `_q_bg` use Go's detached worker. They return after
  local launch and discard the remote reply.
- `brishz_eval_bsh(cmd, opts)` keeps state in a named garden session.
- `brishz_eval_hs` and `_q_hs` use `hs.task` and report failures asynchronously.
- `brishz_eval_out_hs` and `_q_out_hs` additionally return trimmed stdout to a
  callback, or `nil` on failure.

Inside Hammerspoon prefer the `_hs` forms. Synchronous garden calls block
hotkeys and event callbacks for the entire request. Hammerspoon captures Go's
streamed stdout/stderr in temporary files, avoiding full pipes and Unicode
loss from `hs.task` streaming callbacks. The STT garden backend uses this
collector too. See `docs/hammerspoon-garden.md` in the scripts root for the
failure policy, timeouts and tests.

Every command and value reaches the client as an argument, without a shell
interpolation step. Plain Lua `opts` covers `session`, `stdin`, `evalFile` and
`outFile`. Explicit file options retain the compatibility client; normal
stdin is piped directly into Go. Hammerspoon `opts` covers `quiet`, `timeout`
and `onFail`.

### Every `hs.task` writes to files

`core/helpers.lua` replaces `hs.task.new` so that the output of every task
without a streaming callback goes to temporary files, for ad-hoc `hs -c` calls
too. The stock version reads the pipes to EOF on the main thread once the task
exits, so a background child that outlives it freezes all of Hammerspoon until
that child dies. `hs.task.rawNew` is the stock constructor. `hs.execute` and
`io.popen` can still freeze this way: redirect the output of anything they
leave running, as in `cmd >/dev/null 2>&1 &`. Streaming tasks do not freeze,
but lose their last output if a child is left behind.

To diagnose a freeze, run `sample Hammerspoon 2`. If the main thread is in
`create_task_block` and `read`, find who holds the other end of the pipe with
`lsof`; stopping that process unfreezes Hammerspoon without a restart.

## Auto-reload

`reload.lua` watches `~/.hammerspoon/` and `~/scripts/hammerspoon/` recursively
and reloads the whole config when a `.lua` under either changes. Hyper+Cmd+R and
`hs-reload` call `hs.reload` directly, so a manual reload is never affected by
anything below.

A save is rarely a single write — editors write a temp file and rename it, and
anything touching several files fires the watcher repeatedly — so the reload is
coalesced: each event restarts a timer, and the reload happens
`hammerspoonReloadCoalesceSeconds` (0.2) after the last one. Measured, five
saves 100ms apart become one reload, while three saves a second apart still
produce three, which is right: a burst is one edit, a pause means you meant it.
Set `hammerspoonReloadCoalesce` to false to reload on every event instead.

### Holds

While anyone holds `service:hs-reload`, nothing reloads by itself. That is what
`hs-reload-hold` takes and what `hammerspoonReloadHeldBy()` reports;
`hs -c 'return hammerspoonReloadHeldBy()'` answers "why did my save not do
anything".

These used to be their own implementation under `~/.hs-no-reload/`. They are
now the *shared* mode of the general hold mechanism — `service:hs-reload`, held
`--shared` — so `hold-status` lists them alongside every other hold. See
`scripts/docs/holds.md`. The `hs-reload-*` commands are unchanged.

It exists for agentic editing. Reloading mid-edit loads a half-written module,
and worse, leaves the previous code's canvases and timers behind — a state that
reads exactly like a real bug and is not one, which has already cost one
session a detour to disprove.

A directory rather than a single flag file, because several agents edit this
repo at once. One shared flag would let whoever finished first re-enable
reloading under someone still typing; a counter would be worse still, since the
first agent to be killed would leave it stuck above zero and auto-reload dead
for good, silently. One file per holder has no shared mutable state to race on.

The check runs `night_hold holders service:hs-reload` rather than reading those
files directly, and that indirection is the point. A hold now ends when its
holder *dies*, and only night_hold can tell whether a pid is still alive —
anything written in Lua would keep auto-reload suppressed by a crashed agent's
leftover file until something else happened to clear it, which is exactly the
failure this is meant to rule out.

It goes through `taskWithPath` in `core/helpers.lua`, so it is asynchronous
(~7.5 ms, measured) and never blocks Hammerspoon's main thread, where blocking
freezes every keystroke on the machine. That helper also repairs the PATH, which
`hs.task` otherwise inherits bare from launchd. `hammerspoonReloadHeldBy()` is
the one synchronous caller, via `hs.execute`, because it exists to be typed at
and an answer arriving in a callback is no answer at all.

**It fails open.** A missing binary, a broken one, a non-zero exit — all reload.
A hold that ends early is a far smaller problem than one that never ends, and
`hs-reload` and Hyper+Cmd+R always work regardless.

Holds end when their holder releases them or dies. What is *not* covered any
more is an agent that is alive and has simply forgotten: with no deadline
running underneath it, that hold stands until someone releases it. `hold-status`
names it, and `hold-release service:hs-reload --holder <id>` clears it.

Redis would have fit the house style for flags, but reading it from this thread
means a blocking socket round-trip, and an outage would force a choice between
suppression silently failing and auto-reload never running again.

Setting `hammerspoonReloadHeldAlert` to true puts a grey band on screen naming
the holder whenever a reload is suppressed. It is off by default because that is
a band on every save; it uses a fixed alert id, so a burst refreshes one band
rather than stacking a wall of them. Note that all of these knobs are ordinary
globals, so changing one from the console lasts only until the next reload —
edit `reload.lua` to change one for good.

App-scoped modes should use the shared `ModalMode` helpers. qView is defined in
`auto-load/qview.lua`, exposes `qview_bind_v2` and `qview_bind_v3`, and enters
while qView is the frontmost app. Its overlay is positioned in the top-left
corner. Its tag keys (g, b, r, n, m, x), `d` (trash) and `SPC c c` (dup) act
on the file qView showed when the key was pressed: `qviewPathGet` asks qView's
IPC socket (`/tmp/qview-<uid>.sock`, one JSON request and reply per line)
over `hs.socket` at once, and the path travels to the garden as an argument.
Leaving the lookup to zsh inside the garden call could tag, or trash, the next
image instead. App-scoped modes are temporarily suspended while global modes such as
Hyper or Purple are active, then re-sync with the frontmost app after the
global mode stack exits.

Mode overlays are indicator groups (`ModalMode.createIndicatorGroup`): one
canvas per target screen, cached per screen. The screen registry,
`core/screens.lua`, invalidates the cached canvases whenever displays are
added, removed, or rearranged, so overlay positions self-heal without an
`hs.reload()`. Other modules can hook the same event with
`Screens.on("layout", fn)`, or its older name `ModalMode.onScreenChange(fn)`
(the STT recording indicator does this). A visible group whose spec follows
focus or the pointer is re-shown on every active-screen change too.

Which screens an overlay appears on is controlled by the `overlayScreens`
style key, resolved by `Screens.target` (`ModalMode.targetScreens` is the old
name for it). The specs name an intent where one exists: `all`, `primary`
(menu-bar screen), `internal`, `external` (alias `all_external`), `active`
(alias `main`; the focused window's screen), `pointer` (alias `mouse`),
`typing` (where keyboard input goes), `working` (by `screens_working_policy`),
and one screen by `uuid:<U>`, `id:<n>` or `role:<name>`. The full list, and why
`main` here is not zsh's `main`, is in `docs/multi-monitor.md`. Specs that
match no screen (e.g. `external` with no external attached, or `internal` in
clamshell mode) fall back to the primary screen so the overlay is never
invisible. App-scoped modes default to `active`, the screen of the app's own
focused window (it was `primary`, which drew a qView overlay on the laptop
while qView was on the monitor); pass `overlayScreens` in the
mode's `overlay` table to change it. The Hyper banner defaults to `all` via the
`hyper_overlay_screens` global in `core/hyper-mode.lua`, and the Purple banner
via `purple_overlay_screens` in `purple-mode.lua`.

Both global modes draw their banner this way. Hyper and Purple each used to
build one `hs.alert` per screen instead, rebuilt on every entry from
`hs.screen.allScreens()`; neither could draw over a fullscreen space
([issue 3586](https://github.com/Hammerspoon/hammerspoon/issues/3586)) and
neither followed a display being plugged in or unplugged. Hyper moved to a
canvas group behind a `hyper_alert_canvas_p` flag, which is gone: the alert
path it selected between was dead and has been removed.

`bind_v3` defines modal key chords. Key arrays use Hammerspoon key names plus
aliases such as `SPC`, `RET`, and `ESC`. While a chord is pending, the mode
overlay shows the pressed prefix. Valid next keys are consumed and advance the
chord; invalid next keys are consumed and cancel it. `Escape` cancels a pending
chord. Chords have no timeout, so prefix-overlapping chords are rejected.

Purple Mode is defined in `purple-mode.lua` and loaded before the mouse
bindings that use `purple_bind_v2`. Enter it with `Hyper+Cmd+P`. Current
built-in Purple bindings include:

- `Shift+Escape`: exit Purple Mode.
- `q`: send `Cmd+Z`.
- `a`: send `Cmd+Ctrl+H`.
- `d`: send `Cmd+Ctrl+M`.
- `s`: send `Cmd+Shift+M`.
- Arrow keys: move the mouse cursor using the keyboard-mouse helpers in
  `boot.lua`.

The avy grids in `core/mouse.lua` (`screenPositionAvy` and its click, drag,
text-select, and screenshot wrappers) label the screen with two-key
combinations. The label alphabet adapts to the screen: when a screen needs
more labels than the base list provides (bigger monitors), the second-char
alphabet grows minimally with comfort-ordered extension keys
(`avySecondCharExtension`), so small laptop screens always render the classic
grid unchanged. Beyond the two-key ceiling (~7.7k labels, e.g. non-HiDPI 4K),
cells enlarge just enough for full coverage. Extended lists are memoized per
alphabet size in `avyCombinationsFor`.

The grid covers the *working* screen (`screens = "working"` in its params; see
`docs/multi-monitor.md`), not always the focused window's, and **space** moves
it to the next screen, left to right, with the same callback, so a click or a
screenshot started on one monitor can land on the other. Space is in neither
label alphabet, which is why it is free. The grid still overhangs its screen by
one cell on every side, as it always has, so the edge pixels have labels; next
to a second monitor that cell is drawn on the neighbour. `cursorHide`
(hyper+ctrl+space) puts away a menu bar, or a fullscreen app's toolbar, that
macOS left showing. Passing the pointer over the top of a screen is what makes
macOS hide that screen's bar again, so it does that on every screen in turn,
the working screen last, and parks the pointer on the working screen's right
edge, in global coordinates. Warping the pointer is enough: with Brave
fullscreen on the monitor, a warp to its top grew Brave's layer-26 window in
the window list from 24 to 52 points tall, and a warp away shrank it back.
It used to do the working screen alone, and before that took the focused
screen's size without its origin, so on a secondary screen it landed on the
primary one.

## Alerts

`alert/` draws alerts as coloured bands across the screen, one
per live alert, stacked. It replaces `hs.alert`'s single centred box for
everything that goes through `hs-alert` in zshlang: several alerts can be up at
once without hiding each other, long text wraps and the band grows rather than
being cut off, and an optional fullscreen flash makes one impossible to miss.

It is the engine for the Lua config too, which is why alerts raised from a
hotkey and alerts raised from the shell now look and stack the same way.

It is one module in six files: `state.lua` (the namespace, the live state, every
tunable), `colors.lua` (both palettes and how a name resolves), `markup.lua`,
`layout.lua` (measuring, wrapping, where each band goes), `render.lua` (canvases,
the flood, the countdown ticker, animation) and `api.lua`. `boot.lua` lists them
in that order rather than globbing the directory, so the order is visible where
the loading happens. Since it loads files with `dofile`, each file is its own
chunk and a file-local is invisible to the next one, so everything shared across
the cut hangs off an `AlertEngine` table — the same shape `modal-mode.lua` uses
for `ModalMode`. Only the public `alertV2*`/`alert_gateway*` functions and the
tunable `alertV2*` knobs are globals in their own right.

Callers do not name it, though. Everything goes through `alert_gateway`, with
`alert_gateway_dismiss` and `alert_gateway_exists` beside it, and only those
three functions know that the engine is `alertV2`. Changing which engine draws
an alert, or routing a subset of them somewhere else, is an edit at the bottom
of `alert/api.lua` rather than a sweep over every caller. `opts` is
passed through untouched, so callers still use the option names below. The zsh
side has the same shape: `hs-alert` is a gateway over `hs-alert-v2`, with
`hs-alert-v1` still beside it.

For the same reason callers ask for colours by name (`color = "agent"`) rather
than by referencing an `alertV2*Color` table.

Stock `hs.alert` is the `alert_v1` global in `boot.lua` — named for what it is
so nothing reaches for it by accident, and kept only so the old engine stays
reachable by hand from the console.

Anything fired repeatedly passes a stable `id`, which is what keeps a held
volume key from stacking one band per repeat: re-showing an id rewrites that
band in place. The ids in use are `volume`, `input-language`,
`stt-input-device`, `stt-recorder-mode`, `emoji-chooser`, `wifi-chooser`,
`wifi-watcher`, `purple-secure-input` and `nop`. A
message that can be superseded rather than repeated wants one too: the Wi-Fi
chooser shares a single id across the whole connect flow, so `Connecting` is
replaced by its own outcome rather than leaving two bands up.

Callers that used to hold an alert handle and close it now use a fixed id and
`alert_gateway_dismiss`, and pass `seconds = math.huge` where they mean "until
I clear it" — the engine clamps that to its own ceiling, so a caller that dies
cannot leave a band on screen.

It loads after `modal-mode.lua` because it reuses `ModalMode.targetScreens` and
`ModalMode.onScreenChange`, both `core/screens.lua`'s, rather than running a
second screen watcher. An alert whose `screens` follows focus is re-rendered
when the active screen changes. No
canvas mouse events are registered, so every canvas is inert to the pointer and
clicks pass through to whatever is underneath.

```sh
hs -c 'alert_gateway("hello", { seconds = 5 })'
hs -c 'alert_gateway_dismiss("some-id")'
hs -c 'alertV2FromFile("/tmp/message.txt", { position = "bottom" })'
hs -c 'alertV2DismissAll()'
```

The first two are the gateway. The last two are engine entry points with no
gateway of their own: `alertV2FromFile` is what the shell wrapper calls, and
`alertV2DismissAll` has no caller in the Lua config, so neither was given an
indirection that nothing would use.

Options: `id` (re-showing the same id updates that alert in place), `seconds`,
`color`, `position`, `flashSeconds`, `floodFade`, `countdown`, `pinned`,
`screens` (a `ModalMode.targetScreens` spec), `textSize`, `align`, `images`
and `imageSize`.
Everything expires on its own, so a caller that crashes cannot leave the
screen branded.

`textSize` is a point size for that band alone; the default is 15. Wrapping,
band height and the drawn text all follow it, so a large band costs more of the
stack's budget and is truncated sooner, and no other band moves. `align` is
`auto` by default — one short line is centred, anything longer or truncated is
left-aligned — or `left`, `center`, or `block`. `block` keeps a common left
edge across the lines and centres the block as a whole on its longest line,
which is what a list wants in the middle of the screen: `center` would stagger
the bullets, `left` would pin them to the screen edge.

`images` is a list of `hs.image` drawn centred in rows, wrapping as needed,
*instead of* the text, for something the font cannot draw: the emoji pickers'
selection tally uses it, because a Telegram premium emoji's text is only its
Unicode stand-in. The text still names the alert (the heartbeat compares it,
and logs show it). Each image is `imageSize` points square, 2.2 times
`textSize` by default (33). An image band is never truncated, since half a row
shows nothing useful. Each band records the canvas indexes of its fill and text
(`rectIndex`, `textIndex`), which the colour animator and the countdown ticker
use instead of assuming two elements per band.

`alertV2FromFile` is the entry point the shell uses: it reads the message from
the file and deletes it. `hammerspoon -c` hangs on payloads of a few hundred
characters and takes the ipc port down with it until the stuck client is
killed, so the text must not travel in the command string — escaping it or
base64-encoding it makes no difference. `alertV2FromBase64` exists for short
messages typed by hand, where quoting is the only problem.

Payload size is not the only way to wedge `hs -c` — printing to the console
during a command used to do it too. That one is fixed now, by
`core/ipc-fix.lua`; see "The ipc print recursion fix" above. So the old advice
here, to warm every extension with a call of its own before driving anything
interesting from the shell, is no longer needed. Passing a large payload in a
file still is: that is a separate wedge and the patch does nothing for it.

### Stacking and positions

Positions are `top` (the default), `center` and `bottom`, each an independent
stack. Two positions can overlap on a small screen; that is accepted rather
than prevented.

A stack grows away from its anchor edge with the oldest band at the anchor, so
a new alert never shifts the words someone is part-way through reading. For a
top stack that puts the newest at the bottom; a bottom stack anchors at the
bottom edge, which puts the newest on top.

### Height, wrapping and the cap

Text wraps against the actual pixel width and the band grows to fit. The font
is never shrunk. Menlo is used because it is monospaced, which makes wrapping
arithmetic rather than a measuring call per word, and makes command output line
up.

No position may use more than `alertV2MaxStackFraction` (0.45) of a screen's
usable height. Within that budget every alert gets one line before any alert
gets two, and the surplus then goes to the pinned alert and the newest one. So
a sixty-line command output does not push everything else off the screen: the
older alerts collapse to a single line reading `first line ... (+59 more
lines)`. An alert only disappears entirely when there is not room for one line,
and then a band at the anchor edge says how many are hidden. Nothing is
silently dropped.

`pinned` alerts claim their space before everyone else. The agent banner uses
it, so a wall of text elsewhere cannot push it off. From zsh, `alert_pinned=y`
passes it through `hs-alert-v2`; `bell-evacuate` uses it for its red banner.

### The fullscreen flash

`flashSeconds` washes the alert's screens (its `screens` spec, every screen by
default) in the alert's colour before the alert settles into its band. It used
to wash every screen whatever the spec. From zsh, `alert_screens` passes a spec
through `hs-alert-v2`: `alert_screens=active hs-alert-v2 ...`. During the flash all bands are drawn at exactly the
geometry they will keep, so when the wash drains away the words do not move,
resize or reflow — a flash that re-centred its own text would yank it out from
under whoever started reading it. Two flashes at once: last one wins.

The wash is see-through, `alertV2FloodAlpha` (0.33). It has to be impossible to
miss, but it covers every screen and should not black out what you were looking
at to do it. The bands keep their own opacity and stay readable on top of it.

The wash fades in and back out rather than snapping, which otherwise reads as a
glitch instead of as something arriving. Both ramps live *inside*
`flashSeconds`: the flood's total life is exactly what the caller asked for, and
adding the animation moved nobody's timing. The alternative — `flashSeconds`
meaning "time at full opacity", with the ramps added around it — would have
stretched every existing caller silently, and would have broken the banner's
release flash, which is built so that its alert and its flash end together.
Neither ramp may take more than 40% of the window, so even a very short flash
still reaches full colour in the middle. `alertV2FloodFadeInSeconds` (0.10) is
shorter than `alertV2FloodFadeOutSeconds` (0.20) because arriving is an alarm
and wants to be abrupt, while leaving is a release and wants to drain. The ramp
is a smoothstep, redrawn `alertV2AnimationFps` (30) times a second; a linear
ramp reads as stopping abruptly at both ends. That knob now paces every animated
thing, not just the fade — see Colours below.

`floodFade = false` restores the hard cut, and a number sets both ramps to that
many seconds. Only the wash rectangle is animated, never the canvas: fading the
canvas would fade the band copies drawn on it and then pop them back to full
opacity the moment the flood died. The fade is derived from the clock rather
than stored on the canvas, because the flood is torn down and rebuilt whenever
an alert arrives or a countdown ticks, and a fade held on the canvas would be
wiped by the first of those.

### Colours

All of it lives in `alert/colors.lua`, which is the point of that file existing:
the palette should be readable at a glance rather than reconstructed from the
engine around it.

Callers name a colour as a string rather than passing a table, because the shell
is a first-class caller here and a table literal would have to survive
`hammerspoon -c` quoting. A name resolves in this order, first match winning:

- the five originals — `default`/`warn`/`amber`/`crit`/`agent`/`free`/`notice`,
  backed by `alertV2DefaultColor` (dark slate) for ordinary alerts,
  `alertV2WarnColor` (amber) for something that wants attention without being on
  fire, `alertV2AgentColor` (crimson) for the agent banner, `alertV2FreeColor`
  (blue) for its release flash and `alertV2NoticeColor` (grey) for the
  hidden-alerts band. These stay separate globals, read live, so overriding one
  in a console takes effect immediately;
- the curated palette, `AlertEngine.bandColors`: `success`/`green`, `forest`,
  `ocean`/`info`, `teal`, `sky`, `violet`, `plum`, `rose`, `blood`, `rust`,
  `gold`, `olive`, `slate`, `graphite`, `midnight`, `ink`;
- the animated colours, below;
- any of the ~140 `hs.drawing.color.x11` names, with brightness capped at 0.85
  so `white` or `yellow` becomes a band rather than a highlighter.

Ours resolve before x11 on purpose: several names (`green`, `gold`, `violet`,
`rose`, `teal`, `slate`) exist in both, and a name that reads as a mood should
render as a band. An unknown name is not an error — it falls back to the default
band, because no alert at all is a worse outcome than a plain one.

Everything curated takes its opacity from `alertV2BandAlpha` (0.8), applied by a
constructor so a palette author cannot forget it, and stays dark enough that
white text sits on it. A colour passed in per alert keeps whatever alpha it
carries.

Text colour is not fixed. `AlertEngine.textColorFor` picks black or white from
the band's relative luminance, so an x11 `khaki` band is legible without the
caller thinking about it. The threshold sits above the midpoint, biasing toward
white, because bands are translucent: whatever is behind one bleeds through and
drags its effective brightness down, so a band that measures as borderline light
usually looks darker than it measures.

#### Animated colours

`rainbow-1` walks the hue circle in ten seconds, `silver-pulse-1` breathes a
pale metal band, `wolf-eye-1` swells from near-black to amber-gold and sinks
back, and `red-pulse-1` beats between blood red and bright red every two
seconds. That last one is for "act now" (the critical battery band): the steady
crimson already means "an agent is driving, hands off", so an urgent red has to
move to be told apart from it. The `-1` is a version, not a count: a variant
that spins faster becomes `rainbow-2` rather than replacing the original.

A colour may be a descriptor instead of a table:

```lua
{ animated = true, period = 10, textColor = { white = 1 },
  at = function(now) return <colour table> end }
```

`at` must be a pure function of the wall clock, because that is the only kind of
animation this engine can keep — canvases are torn down and rebuilt on every new
alert, every dismissal and every countdown tick, so animation state stored
anywhere would be wiped. Phase from `now % period` survives all of it, needs no
per-alert bookkeeping, and makes two bands wearing the same colour move in step.
Adding one is a few lines in `colors.lua`; `wave` and `lerp` are there for it.

`textColor` is fixed for the whole cycle rather than recomputed per frame, since
text flipping between black and white mid-cycle would strobe. That is why each
animation's brightness is capped rather than swinging the full range: it has to
stay inside one contrast regime. Anything an `at` returns must carry its own
alpha — assigning an HSB table without one resets the element to fully opaque.

The fullscreen flash follows the cycle too, unless a colour sets
`animate_flood_color_p = false`. Then it paints one fixed shade instead:
`floodColor` if the descriptor names one, otherwise the brightest point of the
cycle, found by sampling once.

That opt-out exists for a colour whose cycle goes dark: `wolf-eye-1`, and
`red-pulse-1`, whose blood-red end would swallow a flash the same way. A flash
is a moment whose whole job is to be impossible to miss, and its phase comes
from the wall clock rather than from when the alert fires — so a colour dipping
near black flashes at whatever brightness the clock happens to be at.
Measured, `wolf-eye-1` spans 0.079 to 0.244 in luminance, and the same command
flashed anywhere across that threefold range from run to run, including a
near-black that read as no flash at all; at `flashSeconds = 5` it sat near the
dark end for seconds. Pinned, it flashes at 0.244 every time.
`silver-pulse-1` never drops below 0.577 and `rainbow-1`'s floor of 0.182 is
about that of the static crimson band, so both animate their flash safely.

The band animates in every case. It is on screen long enough for a cycle to read
as a slow glow rather than as a light going out.

One timer paints all of it, at `alertV2AnimationFps`, shared with the flash's
fade ramps because they are the same job: writing a colour onto an element that
already exists. It runs while a flood is fading, a flood is animated, or a band
that layout actually placed is animated, and stops when none of that holds — so
an ordinary static alert starts no timer at all.

#### Markup spans

Markup spans have their own palette, `alertV2MarkupColors`, because that text
sits *on* a band rather than being one. `grey` and `dim` there are translucent
white rather than fixed greys: dimness is a relation to the background, so a
dimmed span recedes into whichever band happens to carry it instead of assuming
a dark one. A fixed grey looked right on the slate default and was unreadable on
amber.

That palette assumes a dark band, which every curated name is. On a light band —
an x11 name, or `silver-pulse-1` — spans wash out, and `grey`/`dim` disappear
into it entirely. Left alone rather than second-guessed: someone who asked for a
light band with coloured spans on it gets what they asked for, and silently
dropping the colour they named would be the worse answer.

### Peek: holding hyper fades the bands

Bands live at the top of the screen, which is also where tab bars, title bars
and status lines live. So while the hyper modality is held, every band drops to
`alertV2PeekOpacity` (0.08) and comes back the moment hyper is released —
`alertV2PeekBegin` and `alertV2PeekEnd` in `alert/api.lua`, called from
`hyper_modality:entered`/`:exited`, with `alertV2PeekActive` to query it and
`alertV2PeekEnabled = false` to turn the whole thing off. Both knobs are read at
the moment of the peek rather than captured, so either can be changed from the
console without a reload.

What moves is `hs.canvas:alpha()` on the live canvases, not the palette: one
setter per canvas, instantly reversible, no colour recomputed, and with no
alerts up it is two walks over empty tables — which matters, because hyper is
entered and left constantly. The alpha is applied in `newCanvas` rather than
only at the moment hyper is entered, so a band raised *during* a peek comes up
already faint, and so does a canvas rebuilt mid-peek by a new alert, a
rewrapping countdown tick or a screen change. Nothing fades: `alpha()` and
`show()` with no fade time are both immediate, so it reads as a card being
lifted rather than as an animation.

It is visual only. No timer is touched, so an alert whose lifetime runs out
mid-peek dies on schedule instead of reappearing stale when you let go.

The state is a flag rather than a counter, because that is the shape of the
hooks: a modality entered while already entered fires `entered()` again, and a
stray `exited()` has to land on "not peeking" rather than on -1. Two begins and
one end therefore leave the peek off, which is the safe direction — the worst an
uneven pair can do is show alerts that could have stayed hidden.

Three things are deliberately excluded:

Purple. It is a sticky mode you can sit in for minutes at a time, and hiding
alerts for minutes is not peeking, it is hiding them.

The hyper indicator. The star at the top of the screen is a `hs.canvas` from
`ModalMode.createIndicatorGroup`, not an alert, and it stays fully opaque: it is
the mode indicator itself, and its red variant is the Secure Input warning. The
peek only ever walks `alertEngineState.canvases` and `floodCanvases`, so the
indicator groups are never reachable from it.

`hs.alert` (v1). Its canvases live in a module-local table with no public
accessor, so fading them would mean a `debug.getupvalue` reach into the
extension's internals — fragile, and for nothing: v1 is down to a `require` in
`boot.lua` and one call inside an `if false then` block. Not worth retrying.

#### Bands that must not fade

An alert raised with `peek = false` is exempt: `AlertEngine.peekAlpha` returns 1
for as long as any such band is up. It exists for the hyper+F1/F2 brightness
band and the hyper+ctrl+F1/F2 contrast one, a case the peek could not have
anticipated — those keys deliberately leave hyper *entered* so the level can be
stepped repeatedly, so the peek was fading the one band the keypress exists to
show.

The exemption is coarse on purpose: one exempt band holds the peek off for every
band on screen, not only for itself. Exempting a single band would mean
splitting a stack across a canvas per group, because a canvas carries the whole
stack for one screen and position, and `hs.canvas` has no per-element alpha —
`c[1].alpha = 0.2` is rejected outright, only `fillColor` carries an alpha
channel, and rewriting colours would collide with the animator that repaints
them. Worth doing if it ever grates; in the case it was written for, the exempt
band is normally the only one up.

It re-dims on its own. `alertV2Dismiss` calls `AlertEngine.render`, which
rebuilds every canvas through `peekAlpha`, so the moment the exempt band expires
the rest go faint again if hyper is still being held.

## Agent focus banner

`core/agent-banner.lua` shows a banner while a coding agent is driving the GUI
and needs the focus left alone, so a human and an agent can share the machine
without either guessing about the other. It is a thin wrapper over the alert
engine: a crimson, pinned, counting-down alert with a fixed id. It is driven
from the shell:

```sh
hs -c 'agentBannerOn("what it is doing", 900)'   # seconds; default 30 min
hs -c 'agentBannerOff()'
hs -c 'return agentBannerActive()'
```

It washes each screen for `agentBannerFlashSeconds` (0.35 by default; 0 skips
it, and a third argument to `agentBannerOn` sets it) before settling into its
strip — see the flash notes above. `agentBannerOff` flashes
`agentBannerReleaseFlashSeconds` (0.5) of blue the same way; the moment the
machine is free again is the one worth noticing, so it lingers longer than the
raise. Both are long enough to pay for the flash's fade in and out, which the
old hard-cut values were not.

Re-calling `agentBannerOn` with the same message refreshes the countdown
without re-flashing, so a long task can heartbeat without strobing. A changed
message does flash again. The banner always expires on its own, so an agent
that crashes or forgets cannot leave the screen branded.

## Battery low banner

`core/battery-low.lua` puts a pinned band across the top of every screen once
the Mac is on battery and macOS's estimate (`hs.battery.timeRemaining`) runs
short, in two stages:

- **Low**, at five minutes or less: amber,
  `Battery low: about 4 min left (5%) - plug in now`.
- **Critical**, at two minutes or less: pulsing red (`red-pulse-1`, see
  Animated colours), `Battery critical: about 1 min left (2%) - plug in now`.
  It pulses so it cannot be mistaken for the steady crimson agent banner. The
  word in the text carries the stage too, for anyone who cannot tell amber
  from red.

The band washes the screens for one second when it appears and again when it
turns red, and otherwise refreshes its text without flashing.

The stage is **latched**: it only escalates, and only AC power takes the band
down, after which a three-second green "On AC power" band confirms the cable
took. The estimate is a running average that swings with load, so without the
latch a machine hovering near a threshold would raise and drop the band, or
flip its colour, every minute; and quitting a heavy app to buy time would hide
a warning that is still true.

Two gaps in the estimate are covered by charge floors: macOS reports `-1`
("calculating") for a minute or two after unplugging, and the estimate tends
to be optimistic in the last few percent. At or below 2% the band is at least
low, and at or below 1% it is critical, whatever the estimate says.

An `hs.battery.watcher` catches the cable going in or out at once; a 30-second
poll is the backstop for the estimate crossing a threshold between the moments
macOS posts a change. The knobs are globals: `batteryLowMinutes` (5),
`batteryCriticalMinutes` (2), `batteryLowPercentFloor` (2),
`batteryCriticalPercentFloor` (1), `batteryLowFlashSeconds` (1).

To test without unplugging, hand the check a fake reading. The next real check
(30 seconds at most, or immediately with no argument) takes it down again on
AC:

```sh
hs -c 'batteryLowCheck({source = "Battery Power", minutes = 3, percent = 4})'   # low
hs -c 'batteryLowCheck({source = "Battery Power", minutes = 1, percent = 2})'   # critical
hs -c 'return batteryLowActive()'
hs -c 'batteryLowCheck()'
```

## Stepping a display level

hyper+F1/F2 steps brightness and hyper+ctrl+F1/F2 steps contrast. Both are
`core/level-stepper.lua`, instantiated twice from
`core/window-media-bindings.lua`, and both are dispatched by the chord tap in
`core/blackout-lock.lua` rather than by `hs.hotkey`, because Carbon drops these
presses like it drops the blackout chords.

The stepper exists because the keys outrun the bus they drive. One DDC
operation costs 200-380ms on this panel and a locked step is a read plus a
write, so about 600ms; key repeat is about 30ms. One detached job per press
overlapped them ten to one, and unserialised DDC does not lose steps so much as
invent them: ten concurrent decrements once measured *one step brighter* than
they started. `h-ddc-lock-do` in `system.zsh` fixed the corruption, but a lock
on its own turns a one-second key hold into twenty seconds of queue.

So presses are coalesced at the source. One garden call is in flight at a time;
presses arriving during a flight accumulate into a pending delta and leave as a
single larger one, so the total always matches what was pressed while the number
of round trips stays proportional to *time* rather than to keystrokes. The call
asks for the new level in the same breath, which costs nothing extra and makes
the optimistic level self-correcting after every flush rather than drifting.

Brightness and contrast are one instance each because they are the same problem
on the same bus under the same lock: every measurement above was taken against
the bus, not against either axis. The knobs are per instance and live-editable
from the console, read at press time rather than at load; their defaults are
`kKnobDefaults` in `core/level-stepper.lua`:

    hyper_brightness_step              hyper_contrast_step
    hyper_brightness_band_seconds      hyper_contrast_band_seconds
    hyper_brightness_bar_cells         hyper_contrast_bar_cells
    hyper_brightness_trust_seconds     hyper_contrast_trust_seconds
    hyper_brightness_screens           hyper_contrast_screens
    hyper_brightness_fallback_screens  hyper_contrast_fallback_screens

### Which display a press steps

The active screen's, the one with the focused window, resolved on every press
through `core/screens.lua` and sent to zsh as `id:<n>`. The `*_screens` knob
takes any screen spec, so `hyper_contrast_screens = "pointer"` makes contrast
follow the mouse instead. A display the family cannot drive is skipped. That
only matters for contrast on the laptop panel, which has none, and those
presses go to `*_fallback_screens`, the external displays.

This used to be left to zsh's default selector, `main`. That is the menu-bar
display, which with the lid open is the laptop panel. So the brightness keys
stepped the laptop while you worked on the monitor, and the contrast keys did
nothing at all, because `contrast-inc-internal` does not exist. The band said
"…" and nothing else.

Every target has its own flight state: reading, trust window, pending and sent
deltas. A reading from one panel never clamps a step meant for another, and a
reply that lands after focus moved still belongs to the display it was sent to.
Each reply line is `<id> <level>`, so a display that does not answer cannot
shift the other rows. With one display the band's title names it
(`Contrast · <display name>`); with several, each row carries its display's name.

`trust_seconds` is how long a reading off the panel is worth believing. The
cache is authoritative only until something else writes, and three other things
do: `brightness-auto-loop` on a 3s cycle, `display-black-on-loop` on a 5s one,
and the monitor's own buttons, which we cannot see at all. Past it the band
shows an ellipsis rather than a stale number. The reply is ~600ms behind the
press, and being briefly uninformative beats being briefly wrong.

### Why contrast is on ctrl

Chosen on a live test: ctrl+F1 and ctrl+F2 do nothing on this machine. On paper
they should. Entries 12 (turn full keyboard access on/off) and 7 (move focus to
the menu bar) in `com.apple.symbolichotkeys.plist` are both still marked
`enabled`, on keycodes 122 and 120 with mask `0x840000`.

That `0x800000` is not the fn key. There is no fn key here: `hidutil` maps
`0xFF00000003` (fn/globe) to `0x70000006D` (F18), which is the hyper toggle. It
is the tag macOS puts on every function-key event, which is exactly what
`chordFor` records measuring: "every F-key press here carries it, successes
included". So an ordinary ctrl+F1 satisfies both masks, and the likeliest
explanation for their inertness is that Full Keyboard Access moved to its own
Accessibility control and left those entries dead.

If one ever wakes up, nothing binds F1 or F2 with alt, and the chord is defined
in exactly one place: the ctrl branch in `chordFor`.

## Blackout keyboard lock

`core/blackout-lock.lua` makes a blacked-out screen deaf as well as dark.
hyper+shift+F1 blanks every display, but on its own that changes nothing about
input: whatever had focus still has it, so a brushed key types into a window
you cannot see, a hardware brightness key raises the level you just cut, and
any other hyper chord fires blind. While the blackout is up, the lock swallows
all of that. Four chords still do something: the one that ends the blackout,
the two that tighten it, and hyper+F10, which mutes.

It is an `hs.eventtap`, which runs before Carbon hotkeys and before any app, so
returning `true` from its callback drops an event for everyone at once — every
other hyper binding and every app shortcut included. It taps `keyDown`, `keyUp`
and `systemDefined` (the hardware brightness and media keys), and with
`blackoutLockMouse` on, mouse buttons and scroll. Movement and `flagsChanged`
are left alone: a lone modifier is harmless, and the escape chord's modifiers
are read off the F2 event itself.

Exactly five things pass through from a keyboard. F18, the physical hyper key,
so the hyper modal can still be entered; F2 with shift while hyper mode is entered —
whatever else is down with it, since Sticky Keys is on and a modifier left
stuck must not turn the one way out into a dropped press — which goes through
`blackoutRestore`, releasing the lock synchronously before asking the garden to
run `brightness-on-all-loop` (falling back to `blackoutNativeRelease` when that
call fails), so the keyboard is back at once; F1 with shift
*and* cmd while hyper mode is entered, which marks the blackout lock-first and
leaves it up; and F1 with cmd *alone* while hyper mode is entered, which locks
the macOS session on the spot and leaves the blackout up as well. Those last
two are the inputs the lock passes that do not end the blackout, and neither
can do anything but make the way out stricter.

The fifth is hyper+F10 with no other modifier. Outside the lock it toggles mute
as always. Under the lock it only mutes: if the default output is not muted, it
plays `blackoutMuteSound` on it (the screen is black, so a sound is the only
acknowledgement) and mutes once the cue has played. If the output is already
muted it does nothing, so a stranger at the keyboard can quieten the room but
never unmute it.

The contrast keys, hyper+ctrl+F1/F2, are deliberately *not* among them, for the
same reason the brightness keys are not: a screen that has been blacked must
not be adjustable from the outside any more than it is readable. They are
dropped by falling through the lock tap's `not flags.alt and not flags.ctrl`
guard rather than by a rule of their own, which is easy to read as an
oversight, so the guard says so in a comment.

Passed is not the same as delivered. The lock tap merely declines to drop those
four; the chord tap below swallows the three chords itself, so none of them
ever reaches an app. The `hyperEntered()` guard is what makes that safe — the
chord tap runs exactly while hyper mode is entered, so nothing is let by that
has no tap waiting to eat it.

### Ending a blackout without BrishGarden

F2, the expiry, rung three, and the wake and unlock branches of
`core/power-watcher.lua` end the black through the garden, and on 2026-09-30 a
garden that was down meant the keyboard came back while the screen stayed
black, with nothing on it to say why. On a DDC monitor in clamshell that is a
trap. So each of those calls passes an `onFail` (see
`docs/hammerspoon-garden.md` in the scripts root), and a failed call runs
`blackoutNativeRelease` in `core/blackout-lock.lua`, which does the same with
nothing but binaries:

- It kills the keep-black loop: every process whose command line carries
  `DBLACK_LOOP_MARKER`, with everything below it, matched in Lua against one
  `ps` listing.
- It runs `hs.screen.restoreGamma()`, and again 0.5 s and 1.5 s later, since a
  killed iteration's gamma write travels over `hs -c` and may land after it.
- It puts back the levels zsh saved in redis (`display_black_saved`), re-resolving
  each display by its UUID (by its CGDirectDisplayID for a row older than the
  UUID field) through `brightness -l` and `m1ddc display list detailed`, since
  the saved local ids are positional. Built-in panels go through `brightness
  -d`, DDC panels through `m1ddc ... set luminance` and `set contrast`, one
  write at a time. An unknown level follows zsh's chain: the display's
  last-good level from redis, then the fallback, never below the restore
  floor. See "An unknown level is not leave it alone" in
  `docs/external-display-brightness.md`. The logic is pure Lua, from
  `kFallbackBrightness` to `@end blackout-restore-pure`, so a plain `lua`
  interpreter can test it on its own.
- When every row was restored it deletes the key, as `display-black-off` does,
  and a band says the blackout ended without BrishGarden. A display that is not
  attached, or a redis that is down, gets a crit band instead.

It is a second implementation of `display-black-off`, kept to what brings a
screen back: pending rows and the blackout's `caffeinate -d` are left to zsh,
and the DDC writes skip zsh's per-panel lock, because the loop, the other
writer, has just been killed. Running it after a call that did get through is
harmless, since it writes the same saved levels. Both sides carry
`@duplicateCode` tags (`736a48d0...` for the restore, `3c6fa387...` for the loop
marker, `b8f04aad...` for rung three's order), so a change to one can find the
other.

Starting a blackout has the mirror problem: hyper+shift+F1 locks the keyboard at
once and asks the garden for the black. When that call provably never reached
the garden, nothing went black, so `blackoutChordBegin` takes the keyboard lock
back and a crit band says "No blackout". Only for a blackout that press started:
one already up keeps its lock and its lock-first mark.

To test any of this without touching the screen, set `garden_port_override =
7231`, swap `alert_gateway` and `redisGet` for stubs (a real
`display_black_saved` row would be written to the monitor), and set
`blackoutLockEnabled = false` and `blackoutLockScreenEnabled = false`. With the
latter, rung three still runs its release and only prints the panel-off and the
lock.

### Automation is not what the lock is for

The lock exists to stop another *person* physically using the machine while the
screen is black. It was never meant to stop software, and for a while it did
anyway — which cost two nights of unattended GUI testing, and swallowed the
clipboard manager and the speech-to-text tool along with the stranger. So the
allowlist above applies to physical input only; locally generated events go
through untouched, whatever key or button they carry.

The discriminator is the event source state id, read off the event itself as
`eventSourceStateID` and tested before any of the key rules. There are two
well-known values, and both are still dropped:

- `kCGEventSourceStateHIDSystemState`, `1`. The physical input stream — the
  hand on this keyboard, the hand on this trackpad. The case the lock is for.
- `kCGEventSourceStateCombinedSessionState`, `0`. The generic source an event
  carries when whoever posted it created none of its own. Denied deliberately,
  and denying it is the reason the check tests two values rather than "not
  HID": being the generic state makes it the likelier vehicle for something
  injected, or arriving from off the machine, which is exactly what the lock
  must still catch. It costs local tools nothing, because a local tool posting
  events always has a source of its own.

Anything else is a *private* source id. A private id can only come from a
process running on this machine, so it passes: this config, an agent driving a
test instance, and any other local tool that posts events.

**The private id is not a constant, and must never be compared to a literal.**
It is minted per event source, so it differs between launches and between
tools: two Hammerspoon-made events measured on this machine came back
`1364438702` and `841834532`. The only sound test is "neither well-known one",
which is what the code does. An equality check against a value someone once
observed would pass on one launch and deny on the next, and the failure would
look like a flaky lock rather than a bug.

`eventSourceUserData` is `0` throughout and carries nothing, so it is not used.
An id that is not a number at all falls through to the key rules rather than
passing — the read fails toward the lock, not away from it.

Nothing is logged per event, which at keystroke rates would be its own problem.
Instead the module counts what the rule let through, and
`hs -c 'return blackoutLockPassed()'` reads the count: take it before and after
posting a synthetic event and the difference answers "did it land". It counts
only this rule, so F18 and the three chords — a hand at the keyboard — do not
move it, and a Hammerspoon reload resets it along with the chunk.

**Post and read in separate `hs -c` invocations.** The tap callback runs on the
main thread's run loop, which has not turned yet when `post()` returns, so a
before/post/after sequence inside a single invocation always reports no change
— and putting `hs.timer.usleep` between them makes it worse rather than better,
because that blocks the very run loop the callback is waiting on. Two people
hit this independently and both read it as the change having failed:

```sh
before=$(hs -c 'return blackoutLockPassed()')
hs -c 'hs.eventtap.event.newScrollEvent({0,0},{},"line"):post()'   # scrolls nothing
after=$(hs -c 'return blackoutLockPassed()')
```

A zero-delta scroll is the safe probe: the lock taps `scrollWheel`, so it
exercises the rule, but it moves no window and types into nothing.

Two taps are in play during a blackout, and they do different jobs. The lock
tap above only ever decides what to *drop*. The chord tap is separate: it runs
whenever hyper mode is entered, black screen or not, and it is what actually
dispatches hyper+shift+F1, hyper+cmd+shift+F1, hyper+cmd+F1, hyper+shift+F2,
the bare hyper+F1/F2 brightness keys and the hyper+ctrl+F1/F2 contrast ones,
because Carbon drops those presses — see "When a hyper chord does nothing"
below. Since a tap that deletes an event hides
it from every tap after it, the order macOS calls them in must not change the
outcome, so the chord tap repeats the lock's own rule rather than relying on
it: while the lock is up, the only chords that do anything are the one that
ends the blackout and the two that tighten it. The ordering really
does vary — `hs.eventtap` inserts at the head of the chain, and the chord tap
is rebuilt on every hyper entry while the lock tap is built once at black-on,
so the chord tap is almost always asked first. Almost is the whole reason the
rule is written twice.

What F2 leaves on screen is decided when the blackout starts, not when it ends,
and there is a ladder of three rungs deciding it. Each rung is reachable from
the one below, a blackout climbs it and never descends, and the only way off it
is the blackout ending.

Rung one, hyper+shift+F1, is the plain blackout. F2 within the grace period
restores straight to the desktop; past it, the session is locked with
`hs.caffeinate.lockScreen()` first and the display restored a moment later — a
blackout up for an hour is one nobody is watching, so whoever ends it meets the
login screen.

Rung two, hyper+shift+cmd+F1, starts a blackout marked lock-first, via
`blackoutBegin(true)`, and F2 then locks first at any age. Pressed during a
blackout that is already up it marks *that* one, through `blackoutUpgrade` —
which sets the mark and touches nothing else. Not the garden, which would
restart the keep-blank loop on a screen that is already black; not
`blackoutLockOn`, which would rebuild the tap and restart the expiry from the
press rather than from the start of the black.

Rung three, hyper+cmd+F1, is not a blackout at all. It ends whatever blackout
is up, turns the panel off and locks the session, in the order of zsh's
`display-off-lock`: `h-blackout-release` in the garden, then `pmset
displaysleepnow`, then `hs.caffeinate.lockScreen()`, and `pmset
displaysleepnow` once more 0.7 s later, since locking can wake the panel. Only
the release goes through the garden, since only zsh knows every display's
levels. The lock waits for it at most 3 s, and a failed release falls back to
`blackoutNativeRelease` (see "Ending a blackout without BrishGarden" below),
which finishes behind the lock. The way back is whatever wakes a sleeping
display, meaning any key or any click, and nothing of ours has to run for it to
work.

Until 2026-09-30 the whole rung was `display-off-lock` in the garden, whose
`os-lock` runs `CGSession -suspend`. macOS 14 no longer ships that binary, so
the rung slept the panel and never locked the session; with the garden down it
did neither, and an escalated blackout left a black screen, a live keyboard and
an unlocked session. `os-lock` itself now falls back to
`hs.caffeinate.lockScreen()` over `hammerspoon -c` when the binary is missing.

It used to be a blackout, and that was a trap with no exit. `blackoutChordBegin`
plus `lockScreen` left the keep-blank loop running across the lock. The loop
re-asserts brightness 0, contrast 0 and black gamma on every display every few
seconds, the login window included; the brightness keys lose to it; and no chord
reaches a tap in a locked session. In clamshell there is no second display to
fall back on and Touch ID is behind a shut lid, so the only way back in was
opening the lid. `h-blackout-release`'s own docstring had warned about this
exact shape, for the wake case.

The `caffeinate -d` a blackout also holds is not part of the trap, though it
reads like it should be. It asserts `PreventUserIdleDisplaySleep`, which stops
an *idle* display sleep and not a forced one, so `pmset displaysleepnow` turns
the panel off with the key still held. Measured, after this was first written
down the other way round. `display-off-lock` releases it anyway, because
`h-blackout-release` is how the loop is stopped and the key goes with it.

Rungs one and two keep the loop, because "stay dark while the machine keeps
working" is what they are for, and they leave the session unlocked, so the chord
that undoes them still arrives.

The panel-off before the lock means the common case, a lit screen, goes dark at
once rather than flashing the lock screen first. Escalating from a live blackout
does show the desktop for as long as the DDC restore takes, a second or two.
That is accepted: the alternative is locking first and restoring behind the
login window, which trades a second of desktop for a second of lock screen and
adds one more way to get stuck.

There is no chord back from rung three, and there is not meant to be. Once the
login window is up, no chord of any kind reaches this config: the user session
stops receiving key events, so both taps go blind and even F18 never arrives.
Hyper does not work at all while the session is locked. That is worth stating
plainly, because from the outside it looks like the escape chord specifically
has broken, and it has not. Nothing is being delivered to anything.

From rung three that costs nothing, because the way back is the OS's: wake the
display, meet the login window at its normal brightness, unlock. Rungs one and
two are the ones that need something of ours to notice the way out, and two
things listen for it:

- `swift/lock_watcher.swift`, which runs `h-hook-unlock` in the garden. That is
  the whole unlock hook, the audio guard and the battery limit included, and it
  keeps working while Hammerspoon is reloading.
- `core/power-watcher.lua`, which calls `h-blackout-release` and does the Lua
  half itself, on `screensDidUnlock`. Just the blackout, because the rest of
  that hook is not safe to fire twice.

The redundancy is not theoretical. The Swift watcher was found dead, weeks
after quietly exiting, and with it the only way back from a black locked screen;
see "Nothing was watching the unlock" below. Rung three no longer has a stake in
that argument, which is the strongest thing to be said for the redesign: the
rung that locks you out is the one rung that now depends on none of it.

Which rung a blackout is at lives in `rung`, and like the mark it is only ever
raised. It goes no higher than two, since rung three starts no blackout, and it
is not persisted: a recovered blackout reads its rung back off the mark.

The mark belongs to whoever *starts* the black, because the person who presses
F2 might be an adversary; that is why there is no cmd chord on F2. The upgrade
does not weaken that rule, it is the same rule read the other way round: the
mark only ever moves toward locking, so a later press can make the way out
harder and nothing can make it easier. A blackout cannot be talked back down
to a relaxed one; the only thing that clears the mark is the blackout ending.
A reload used to lose the start time, so F2 restored without locking; now it
does not, while redis is up.

### Releasing the keyboard is not ending the blackout

Those are two events, and they are two functions. `blackoutLockOff` gives the
keyboard back and touches nothing else. `blackoutEnded` forgets the blackout —
the start time and the lock-first mark, and the saved copy in redis with them —
and it is the *only* place the mark is ever cleared.

They used to be one. `blackoutLockOff` cleared `since` and `lockFirst` on its
way out, so anything that merely wanted its keyboard back cancelled the
screen-lock decision on the way past — `hs -c 'blackoutLockOff()'` most of all,
which is the documented way to do exactly that. F2 afterwards restored straight
onto a live desktop. The mark is supposed to move only toward locking; that
path moved it the other way, and did it silently.

In practice the two do go together, because the lock is armed with the mark and
released when the black ends, and that stays the normal case: every caller that
really is ending the blackout now calls both. `blackoutRestore` does, in that
order — the keyboard comes back first, as before, and `shouldLockScreen` has
already read the mark by then, so nothing it decides can be undone underneath
it. So does the wake watcher, a wake being a login screen anyway. So does
zsh's `display-black-off`, in one `hs -c` so a slow garden still costs one
round trip.

Forgetting to call `blackoutEnded` somewhere is not dangerous the way the old
clobber was. A stale `since` makes `shouldLockScreen` say yes, so the failure
is an extra login screen rather than a skipped one — the direction this module
errs in everywhere else. A stale redis key is handled already: recovery deletes
it when `display_black_saved` is gone.

The persistence format did not change, so no migration: the same two fields,
read by the same loader.

Start time and mark are kept in redis under `blackout_lock` — epoch seconds, a
space, `0` or `1` — whenever redis is available. On load the module reads the
key back, but trusts it only if the zsh side's `display_black_saved`, the "is
anything blanked" flag, is present too; otherwise the blackout ended while
Hammerspoon was not running to hear it, and the stale key is deleted. A
recovered blackout gets its tap re-installed with the expiry that remains, so
a reload no longer drops the keyboard lock either. `redisGet`, `redisSet` and
`redisDel` in `core/redis.lua` return `(value, ok)`, `ok` false meaning redis
unreachable rather than key absent; if it is down at load, recovery retries.

The knobs are globals in the usual `x = x or default` style. The values are
deliberately not repeated here: they are in `core/blackout-lock.lua`, and a
number written in two places is a number that drifts — this section said a week
for a while after the code had moved on.

- `blackoutLockEnabled`. When false, the F1 chords black the screen as they
  always did and install no tap; they still call `blackoutBegin`, so the age
  rule above holds regardless.
- `blackoutLockMouse`. Whether clicks and scroll are swallowed.
- `blackoutUpgradeSound`. The cue an upgrade plays, as a name from
  `/System/Library/Sounds`, or false for silence. A name rather than an on/off,
  so the knob picks the sound instead of gating one written into the code.
- `blackoutLockNowSound`. The same, for rung three reached on a blackout
  already up. Distinct from the one above on purpose: by then there is no
  screen left to tell the two rungs apart on, so they are told apart by ear and
  by nothing else.
- `blackoutLockScreenEnabled`. Whether `hs.caffeinate.lockScreen()` is really
  called. Every lock in the module goes through one `lockSession` helper, so
  setting this false turns them all into a console line for the length of a
  test — locking the session is the one thing here a test cannot undo, since it
  lands the tester on the login screen where Secure Input hides the very chords
  that would get them back. Deliberately *not* written in the `x = x or default`
  style of the others: a reload re-arms it, because an override that outlived
  its test would quietly break the invariant this module exists for, and the
  cost of re-arming is typing it again.
- `blackoutNoteFile`, `blackoutNoteSeconds`. The blackout note: where it is read
  from, and how long it holds a starting blackout back. See "The blackout note"
  below.
- `blackoutLockScreenAfterSeconds`. A blackout older than this locks the
  session before the display is restored. 0 locks first every time; false
  never does. A lock-first blackout ignores it and always locks.
- `blackoutLockMaxSeconds`. An expiry backstop: a blackout older than this is
  forgotten and ends by way of `blackoutRestore(true)`, the session locked,
  then the screen back. Deliberately long, because the chord, a wake and the
  shell are the real ways out and a blackout over a holiday must not end by
  itself; it exists so the lock always ends, on a login screen rather than an
  unlocked desktop behind black.

It is driven from the shell too:

```sh
hs -c 'blackoutLockOn(seconds)'       # seconds optional; a short value is for testing
hs -c 'blackoutLockOff()'             # keyboard back; leaves the blackout's
                                      # own state, lock-first mark included
hs -c 'blackoutEnded()'               # the black is over: forget it, mark too
hs -c 'return blackoutLockActive()'
hs -c 'return blackoutLockPassed()'   # automated events let through since load
hs -c 'blackoutRestore()'             # what hyper+shift+F2 does
hs -c 'blackoutRestore(true)'         # lock the session first, always; shell only
hs -c 'blackoutUpgrade()'             # mark a blackout already up as lock-first
hs -c 'blackoutLockNow()'             # what hyper+cmd+F1 does, fresh or not
hs -c 'blackoutNativeRelease("hand")' # end the black without the garden: loop,
                                      # gamma, and the levels saved in redis
hs -c 'blackoutChordRun("black")'     # the whole chord path, note gate and all;
                                      # also "black-lock-first", "black-lock-now",
                                      # "restore"
hs -c 'blackoutLockScreenEnabled = false'   # stand the session lock down for a
                                            # test; a reload re-arms it
hs -c 'return blackoutNoteText()'     # the pending note, or nil
hs -c 'blackoutNoteShow()'            # show it and nothing else
hs -c 'return blackoutNotePending()'  # is a note holding a blackout back?
hs -c 'blackoutNoteFire()'            # stop waiting; black now
```

There are five ways out, and every path that ends a blackout takes one of them.
F2, through `blackoutRestore`. The wake watcher in `core/power-watcher.lua`,
which calls `blackoutLockOff` and `blackoutEnded` on `systemDidWake` and
`screensDidWake`, since a wake lands on a login screen anyway. The unlock
branch of that same watcher, on `screensDidUnlock`. The zsh
`display-black-off`, which calls both over `hammerspoon -c` right after its
unconditional gamma restore — the one point every unblack path reaches, whether
F2, `h-hook-wake`,
`h-hook-unlock` from the Swift lock-watcher or the function run bare from
another machine, so the lock can never outlive the black. And the expiry. Rung
three has no way out of its own, since no chord can reach a locked session; it
takes the unlock, which now fires two of these independently.

Only the Hammerspoon side locks the session; a shell restore releases the lock
and brings the display back, nothing more, because it is the owner acting from
ssh, not a hand at the keyboard. The invariant that falls out of all this: the
keyboard lock never releases into an unlocked session on its own. The expiry
locks first, a wake is a login screen already, and the only paths onto a live
desktop are F2 inside the grace period of an unmarked blackout and unlocking
the session yourself — a person's deliberate act either way.

The tap is installed only for the life of a blackout, for the privacy and
latency reasons given in `core/fim.lua`. Its limits all fail toward "the keys
come back", never toward a locked machine. Secure Input — a focused password
field, the login screen — hides keystrokes from event taps, so the lock cannot
block typing there; engaging while it is on shows a warning alert saying so. A
Hammerspoon crash drops the tap silently while the screen stays black, until
the next load recovers it from redis, and macOS disables a tap whose callback
stalls. The engage alert shows before the screen goes black, since black-on is
asynchronous through the garden and the alert is not. There is one band per
rung, and the two of them make a ladder: a plain blackout says "Input locked."
in the amber `warn` band, and a lock-first one says "Input locked. Ending the
blackout locks the screen." in `blood`, a far darker red. The colour carries the
difference because nothing else can: both rungs leave a screen equally black,
and the mark cannot be revoked once it is set, so it has to be legible at a
glance rather than by reading. `blood` is darker than the crimson `crit` of the
Secure Input warning above, which can land in the very same instant.

Rung three has no band of this family, having no blackout to describe. It draws
one alert of its own, "Locking the session now." in `midnight`, darker again,
and only when it is escalating a blackout that is already up. Fresh, it says
nothing: the panel is about to go dark with the person looking at it, and a band
that cannot outlive the `os-lock` behind it is not worth the draw.

A rung reached *later*, on a blackout already up, says a shorter version of the
same thing in the same colour, but by then the band is the wrong instrument: the
screen is already black, so nothing drawn on it can be seen. It is shown anyway
— it costs nothing, and it is right in the moment before the garden's black
lands, on a display the selector missed, or with the keyboard lock disabled —
and a short system sound carries the confirmation that actually reaches a person
in the dark. That is `blackoutUpgradeSound` for rung two and
`blackoutLockNowSound` for rung three. The cues are keyed to the rung *reached*
rather than to the step taken, so climbing to rung three plays the lock-now cue
whether it was reached from rung one or from rung two, while rung two keeps its
own. A *fresh* rung-three start plays nothing, because there is still a lit
screen and the band is the confirmation, for the moment it lasts. A repeat press
at either rung replays its cue, for the same reason the band is re-flashed: a
second press has to look like something other than a dropped one. Sound is the
only signal this module has for the case with no screen left to use.

### The blackout note

A blackout chord is the last thing this machine shows before the screen goes,
which makes it the one moment a reminder is guaranteed to be read: you are
looking at the screen, and you are about to stop. So a blackout that *starts*
can be held back for a few seconds to show you a note you left yourself — "the
render is still going", "unplug the drive".

The writing side is zsh, in `zshlang/auto-load/others/power.zsh`:
`alert-at-next-blackout <text ...>` appends one Markdown bullet per non-empty
line (reading stdin when given no arguments), `alert-at-next-blackout-show`
prints what the next blackout will show, `alert-at-next-blackout-last` what the
last one showed, and `alert-at-next-blackout-clear` drops a pending note —
moved aside rather than deleted, and to the same place a blackout would have
moved it, so the `-last` reader can still show what was thrown away. The file is
`~/tmp/alert_at_next_blackout.md`, under the zsh knob
`alert_at_next_blackout_file` and the Lua knob `blackoutNoteFile`. `~/tmp` is
swept periodically, which is the right lifetime for this: a note nobody blacked
the screen on for weeks is a note that has expired.

That one path is written out in both languages on purpose, rather than asked for
over the garden. A blackout must not wait on a `brishz` round trip, and a path
fetched from a shell that may be wedged is a path that fails exactly when the
screen is about to go black. The two defaults have to agree, and each side's
comment names the other.

When a blackout starts, the note goes up as a centred, pinned Markdown alert for
`blackoutNoteSeconds`; then the file is moved to `<file>.last`, and then the
screen blacks. Centred rather than in the top strip, where the agent banner and
the "Input locked" band live, because this one is meant to be *read*. It is
large (`blackoutNoteTextSize`, 40 points, the band's own size and nobody
else's) because it is read from across a desk in the seconds before the screen
goes, and gold (`blackoutNoteColor`) because a note to yourself is a sticky
note and because gold is nowhere near the warn/blood/midnight ladder, which
means something else entirely. The bullets are block-aligned (see `align` under
Alerts): one left edge, and the block centred on its longest line. There is no
countdown on it — appended to the last bullet it would read as part of the
note, and the band's own lifetime is the countdown anyway.

While the note is up, the lock band goes up too, at the top, in the future
tense for the rung that is waiting: "Input will lock.", "Input will lock.
Ending the blackout will lock the screen.", or "Screen will lock. Input will
lock. Unlock to restore." So the top of the screen says what is about to
happen while the middle says what to remember. It is the same band, under the
same id, that `blackoutLockOn` draws in the present tense when the blackout
fires, which then replaces the promise in place. Shown only when the keyboard
lock is enabled, since that is the only case in which the promise is true.

The rename happens when the blackout actually fires, not when the note is shown.
A reload or a crash mid-countdown therefore loses the blackout and keeps the
note, which is the right way round: a note nobody has read yet is worth more
than a blackout nobody asked for twice.

A second blackout chord during the countdown skips the rest of the wait.
Nothing cancels a pending blackout — the note is a warning, not a confirmation
prompt — so the only question is which rung fires, and the answer is the
*higher* of the pending one and the pressed one, never the later one. A rung-one
press arriving after a rung-three one would otherwise unlock what the rung-three
press had already decided, and in this module the mark only ever moves toward
locking. Chords with no rung of their own — the way out, a brightness step from
a second hyper entry — run as usual and leave the countdown alone.

Only a blackout that is *starting* shows a note. An escalation of one already up
does not: the screen is black, nobody can read anything, and the person pressing
is asking for the lock, not for a delay before it.

For looking at the rendering and for tests, without blacking anything:
`blackoutNoteShow()` puts the note on screen and touches nothing else,
`blackoutNoteText()` returns it, `blackoutNotePending()` says whether one is
holding a blackout back, and `blackoutNoteFire()` ends the wait early.
`blackoutChordRun("black")` — or `"black-lock-first"`, `"black-lock-now"`,
`"restore"` — runs the whole chord path from the shell, note gate included,
which is the only way to exercise the gate without a keyboard.

### Nothing was watching the unlock

Rung three shipped relying on one process to get the screen back, and that
process was already dead. `swift/lock_watcher.swift` is what turns a lock or an
unlock into `h-hook-lock` / `h-hook-unlock`; without it, unlocking restored
nothing, the keep-blank loop went on asserting zero brightness every few
seconds, and the escape chord could not help because a locked session delivers
no keys at all.

What the evidence showed, since the shape of the failure matters more than this
one instance:

- It was started at boot with everything else in `launchers/various-darwin.zsh`,
  and every other session started there was still up 38 days later. So nothing
  swept it. It exited on its own.
- There is no crash report for it, so it was signalled or returned rather than
  crashing in a way macOS recorded. The script itself still runs fine.
- Why it exited cannot be recovered, and that is the actual defect. It was
  launched with `tmuxnew`, which runs the command as the session's only
  process, so the session is destroyed the instant that process exits. The
  pane, the scrollback and the `-v` log went with it. Nothing restarted it and
  nothing said a word.

So the launcher now wraps it in `loop` inside a shell session that outlives it,
with `reval-notifexit` to notify on every exit. A death is now noisy and
self-healing instead of silent and permanent. Hammerspoon listens for the
unlock as well, which covers the blackout specifically even if this watcher is
down again.

The general lesson for anything launched from that file: `tmuxnew` is for
processes whose death should take the session with it. Anything you would want
to *notice* dying needs the session to outlive it.

## When a hyper chord does nothing

A hyper chord fails silently perhaps one press in five, and pressing again
works. Nothing is logged and nothing visibly happens, yet the keypress is still
delivered to the focused app — so a latched Sticky Keys shift is consumed,
which makes the chord look as though it registered. Seen on hyper+shift+F1 and
hyper+shift+F2, and reported independently on the bare hyper+F1/F2 brightness
keys.

What was measured, over fourteen presses: at every failure hyper mode was
entered, the chord's hotkey was listed by `hs.hotkey.getHotkeys()`, the event
carried exactly the right modifiers, Secure Input was off, and the press was
not an autorepeat. Every one of those was identical on the presses that worked,
and the timings overlap completely — 402.2 ms after the modal entered
succeeded, 403.6 ms failed. The single asymmetry: an eventtap watching the same
two keycodes saw all fourteen, including every failure, while Carbon delivered
about four in five. The loss is inside `RegisterEventHotKey`, underneath
anything Lua can observe. That is why these chords are dispatched from a tap in
`core/blackout-lock.lua`, and why a chord that must not fail has no business on
`hs.hotkey`.

Dead ends, recorded so nobody walks them twice:

- The modal's own state. `mode.down` in `modal-mode.lua` genuinely does toggle,
  so a mode that is already entered gets turned *off* by the next F18 press —
  a trap worth knowing, but not this one: the failures all logged
  `entered=true`.
- Sticky Keys. It is on (`stickyKey = 1`), and both the event flags and the
  live hardware modifier state showed shift on every failure.
- Autorepeat. Carbon does not fire a hotkey for an autorepeat keyDown, but
  every captured press had autorepeat 0.
- The `fn` flag. Every F-key press here carries it, successes included, so
  Carbon evidently ignores it.
- Chord bindings. There are none; `chordRoots` is empty, so the chord eventtap
  cannot have swallowed anything.
- A registration race after modal entry. Ruled out by the overlapping timings,
  and by a failure and a success in the same hyper session with no F18 between
  them.
- The `hs -c` wedge that `core/ipc-fix.lua` documents. IPC calls into
  Hammerspoon did land 0.5–1.1 s before all eight early failures, and
  `hs.hotkey` printed a conflict warning on every modal transition because
  STT's global bare F1/F2 collided with the modal's own. Silencing those prints
  with `hs.hotkey.setLogLevel("error")` changed nothing at all.

How to investigate the next one. Instrument at runtime through `hs -c` rather
than by editing files: nothing reloads, so no state is lost and the
auto-reloader stays out of it. Log to a file, because `hs.console.getConsole()`
does not update from inside an `hs -c` call. Filter the tap to the keycodes
under investigation and log nothing else — anything wider is a keylogger. Above
all, wrap the *handler* as well as the key, so that "the hotkey never fired"
can be told apart from "the handler ran and did nothing"; those two have
nothing in common and confusing them wastes the afternoon. Such instrumentation
is runtime-only, so any `hs-reload` clears it — the right default, but it means
a reload mid-investigation silently disarms you.

Synthetic events cannot test a Carbon problem. `hs.eventtap.keyStroke` never
triggers an `hs.hotkey` binding at all, so a posted-keystroke harness reports
failure at every delay and proves nothing. It does reach an eventtap, which is
what makes the tap dispatch testable end to end without blanking the screen.

## FIM completion

`core/fim.lua` puts the fill-in-the-middle completion of `docs/fim.md` on two
hyper chords, inserting one line at the cursor of whatever text field is
focused:

- `Hyper+Shift+Right`: complete with the default provider (`codestral`, ~0.3s).
- `Hyper+Ctrl+Right`: complete with `deepseek` (~1.4s, better output).

It reads the text around the cursor through `hs.axuielement` where the app
exposes `AXValue` and `AXSelectedTextRange`, and otherwise through a
`shift+cmd+up` / `cmd+c` / `right` / `shift+cmd+down` / `cmd+c` / `left` dance
over the clipboard — Purple Telegram's Qt draft box is not in the accessibility
tree at all, and kitty's text area is always empty. The two arrow keys collapse
each selection back to the original cursor: the anchor does *not* stay put
across the two extensions, and without them the second copy returns the whole
document and the cursor ends up at offset 0. See `docs/fim.md`.

The completion appears as a ghost in a violet alert band with the id `fim`: any
key inserts it, `Escape` discards it, and `⇧Escape`, a `cmd`/`ctrl` chord or a
change of app copies it to the clipboard. Hyper and purple keys pass straight
through and do neither — they are held modalities carrying no modifier flags, so
until this they read as ordinary typing and accepted the ghost. A keyDown
eventtap exists only for the duration of a run, never permanently.

The band also shows the context that was sent, dimmed, above the completion —
60 characters of prefix, a `‸` cursor mark, 40 of suffix, with the two newlines
nearest the cursor kept as real line breaks and the rest collapsed to `⏎`.
That is a deliberate exposure of whatever field you were typing in, at readable
size on your own screen; `fimContextInBand = false` turns it off. Because the
band is now `md` markup, every value interpolated into it is escaped first.

Accepting swallows the key you pressed and posts it once the paste has landed —
watched through `AXNumberOfCharacters` where the app exposes it, on a fixed 60ms
delay where it does not. Returning the key from the tap alongside `cmd+v`, which
is what this used to do, has it processed against the pre-paste buffer in any
app that pastes asynchronously (Qt, Electron, WebKit), so an arrow navigated the
old text. Keys typed while the paste is in flight queue behind it and are posted
in order. Auto-repeat across an accept is lost. See `docs/fim.md`.

`fimAppPolicy` decides what the chord does per app, keyed by bundle ID. kitty
(`net.kovidgoyal.kitty`) and Emacs (`org.gnu.Emacs`) are mapped to
`{ hotkey = { mods = {"alt"}, key = "." } }`, so the chord posts *their* FIM
binding instead of running this one — both know their own buffer exactly, and
kitty's text area is not readable through Accessibility anyway. Other values are
`"default"` (run FIM, and what an unlisted app gets via `fimAppPolicyDefault`),
`"ignore"`, and `"ignore_and_notify"`.

`Hyper+Shift+Right` used to move the mouse pointer. Those four
`hyper_bind_v2{mods={"shift"}, key=<arrow>}` bindings in `core/mouse.lua` are
retired — wrapped in `if false then` rather than deleted — since purple mode's
bare arrows already cover keyboard mouse movement. The `purple_bind_v2` arrow
bindings beside them are untouched.

## Pronouncing the selection: hyper+r

`core/pronounce.lua` reads the selected text aloud in German. Pressing hyper+r
again stops it; pressing it on another selection moves on to that. With nothing
selected, it repeats the last text. Settings are
at the top of the file: `pronounceLanguage`, `pronounceVoice`, `pronounceRate`
(slow by default, for learners), `pronounceVolume`.

**Install a Siri voice once per Mac**, since macOS has no command for it: System
Settings > Accessibility > Read & Speak (Spoken Content before macOS 26) >
System voice > (i) > German > Siri. It does not need to be selected as the
system voice. `bin/pronounce.js` picks the best installed voice of the language:
Siri natural, premium, enhanced, compact Siri, and the basic ones. When it
finds no Siri voice, it says so once per reload.

**Why osascript.** macOS 27 shows Siri voices only to Apple's own binaries.
Measured on 2026-12-25: `AVSpeechSynthesisVoice(identifier:)` returned nil for
an installed Siri voice in a compiled Swift program and found it in `osascript`;
`NSSpeechSynthesizer`, which `hs.speech` uses, does not list it either. Under
ssh, `osascript` finds the voice but aborts with errno 1 on Siri's model files,
so test through Hammerspoon. On macOS 14 only the *compact* Siri voices are visible, to any program;
the downloadable "Voice 1" to "Voice 4" (`gryphon-neural`) are hidden even from
`osascript`, so install Anna (Premium) there instead.

**Why it plays the sound itself.** With a "natural" Siri voice (measured with a German and
an English one on macOS 27.3, 2026-12-29), `speakUtterance` reports the end as soon as the
sound is computed. The output then stops after 2.4 seconds, or at once if the process ends:
a sentence of 4.4 seconds lasted 0.3. Anna and the older Siri voices are not affected. So
`bin/pronounce.js` lets the voice write its sound into buffers and plays those as they come,
which also starts sooner.

**Reading the selection.** Accessibility (`AXSelectedText`) is tried first. Apps
that do not answer get a Cmd+C, and the clipboard is restored afterwards. It
refuses only when the focused field is a password field, not whenever Secure
Input is on, which apps leave on by accident.

**Why not OpenAI.** Local speech is instant, free and needs no cache.
OpenAI's `/v1/audio/speech` models shut down on 2027-01-06, and their
replacement, `gpt-realtime-2.1-mini`, "may not match your text word for word",
which is no use for learning pronunciation.

Test: `lua hammerspoon/tests/pronounce-test.lua`.

## Releasing a stuck Secure Input

Chromium turns Secure Input on while a password field has focus, and leaves it
on when the field *disappears* while focused. It then stays on, with hyper's
indicator red, until a text field gets focus. Reproduced on 2026-12-25 in Chrome
159.0.8154.113, Brave (Chromium 159.0.8154.59) and Electron 44.2.0:

| What happens to the focused password field | Secure Input |
|---|---|
| `blur()`, or focus moves to a button or text field | released |
| the element is removed from the page | released |
| the page navigates away | **stuck** |
| the `<webview>` holding it is removed (Electron) | **stuck** |
| the `<webview>` holding it is blurred, but stays (Electron) | **stuck** |
| the user switches to another app (**Chromium 158 only**) | **stuck, in every app** |

Upstream: https://issues.chromium.org/issues/567613584. The last row is
https://crbug.com/577708579: broken by a change of 2026-09-22, fixed by
`998a3a35d7` of 2026-10-29. Brave 158.1.100.62 has it; Chrome 159.0.8154.113 and
Brave 159.1.101.63 do not. Updating the browser is the real cure.

`ioreg`'s `kCGSSessionSecureInputPID` does **not** name the holder. It is the app
that was in front when Secure Input came on: on 2026-12-25 it said Emacs while
Brave held it.

Only the app that turned it on can turn it off. Chromium does so when it stops
being the active app, so `core/secure-input.lua` makes Control Center active for
about 10 ms and gives focus back. Control Center always runs and has no window,
so nothing is shown and no Space switches. What did not work: moving focus inside
the page over Accessibility, an `hs.chooser`, and activating Hammerspoon itself,
which macOS ignores.

The check runs once a second and queries an app only while Secure Input is on. It
acts when a Chromium app is in front and its focused element is not a password
field, twice in a row, and not while hyper, a mouse button or a key is down. It
logs a `secureInput:` line per try. For an embedded web view that is not enough:
Chromium turns Secure Input on again as focus returns. `secureInputVisitFields`
then focuses the forgotten field, its page, and the original element, which makes
Chromium notice. If nothing helps, it waits for a new episode. A browser in the
background is left to hyper, since freeing it is visible.
`secureInputReleaseEnabled = false` turns it off.

**On entering hyper** there is no waiting: hyper leaves the focused field at once,
a password field in use included, because its keys do not work otherwise. In a web
page, `core/hyper-focus-restore.lua` focuses the `AXWebArea` around the field;
Chromium accepts `AXFocused=false` on the field itself and ignores it. If Secure
Input is still on 20 ms later, `secureInputLeave` uses Control Center as above.
Measured in Electron 44.2.0: off after 10 ms for a password field, 37 ms when
stuck. If it is still on, a browser holds it that is in the background, or whose
tab changed since (the last row of the table: the *hidden* tab keeps holding it).
`secureInputReleaseBrowsers` then does by hand what makes Chromium 158 let go:
bring the browser forward, select the tab, blur the field, leave, activate the
browser again. It puts the tab and the app back.

- The once-a-second check remembers the tab that had a password field focused, so
  hyper goes straight there. Otherwise, for instance after a Hammerspoon reload, it
  tries every tab of every Chromium browser.
- macOS lists a browser's windows only while their Space shows. From a fullscreen
  app the search therefore waits for the Space switch to finish.
- A password field that the page has revealed ("show password") counts too: Chromium
  still treats it as one.
- That search runs once per episode. If no tab had it, something else holds it, such
  as a terminal's secure keyboard entry, and hyper stays red.
- It stops if the user switches apps, or uses the keyboard or mouse after hyper.
- The cursor is then no longer in the password field.

Measured with Chrome for Testing 158.0.8127.107, from pressing hyper to being back
in the original app with Secure Input off: 0.4 to 0.6 s for a known tab, 0.7 s for a
search among 11, 1.1 s with a second window; 0.8 to 1.2 s from a fullscreen Space.

Do not call `hs.*` from inside a Lua coroutine: on scion (macOS 27) that aborted
Hammerspoon in LuaSkin's `precallC`, twice.

The indicator turns from red to normal once hyper's keys work. Leaving
hyper in the same window focuses the field again, and Secure Input with it. That
happens after the pressed key's own action, so a key that switches apps cancels it:
when it came first, hyper then M left the browser with the field focused, stuck.

Test: `lua hammerspoon/tests/secure-input-test.lua`.

## Choosers on the focused screen

Every `hs.chooser` (the emoji chooser on hyper+a, the Wi-Fi one, the URL and
tag choosers, and any a Spoon makes) opens on the `typing` screen, the one
keyboard focus is on. Upstream's `show()` with no point always put it on the
primary screen: it sizes the window at the origin, then NSWindow `-center`
centres it on the screen it is on.

`core/screens.lua` replaces the `show` method in the chooser metatable once,
so no caller changes. A `show()` with no point becomes `show(topLeft)` on the
target screen, centred across it and set above centre where `-center` puts
it (`kChooserTopShare`, measured from a native show on the laptop,
2026-10-04). A caller that passes its own
point is left alone. The upstream method stays reachable as
`Screens.chooserShowNative`.

The point needs the window's size:

- **Width** follows HSChooser's own rule from `-resizeWindow`: `:width()` as
  a percentage of `hs.screen.mainScreen()`'s width, or half of it within
  fixed bounds. The rule reads `mainScreen`, so it does too.
- **Height** cannot be read from Lua. After each show, the chooser's window
  is found in the window list (ours, above layer 0, of that width) and its
  height is kept per row count and screen in `hs.settings`
  (`kChooserHeightsKey`), so it survives reloads. Only a chooser's first show
  is recorded: a new chooser's ten rows measured 621 pt on its first show and
  514 on its next, on the same screen, and every chooser here is made afresh
  per press. Both screens gave 621, so a screen with no height of its own
  borrows another screen's for the same row count. Before a height has been
  seen on any screen, a chooser bound for the primary screen takes the
  native `show()`, which records it, and one bound elsewhere is placed with a
  guessed height (`kChooserHeightGuess`): on the right screen, but possibly a
  little off vertically, once per row count.

`hs.screen.mainScreen()` lags the focused screen (see "Where focus is" in
`docs/multi-monitor.md`), so right after focus moves screens the width can
come from the old one. The position always comes from `Screens.target`.

## Wi-Fi chooser: hyper+w

`~/.hammerspoon/init.lua` includes a `hyper+w` Wi-Fi chooser.

The chooser shows cached network names immediately when available, refreshes
nearby Wi-Fi networks in the background, ignores transient scan errors while
keeping the cache visible, marks the currently connected SSID with `*`, and
toggles the selected network. Selecting the current network disconnects from
Wi-Fi. Selecting another network runs:

```sh
networksetup -setairportnetwork <interface> <ssid>
```

This works best for open or previously remembered networks. New protected
networks may still need credentials added through macOS first.

While Internet Sharing serves over Wi-Fi, the interface is an access point
(`interfaceMode` "Host AP") and every scan fails with `kCWNotSupportedErr`
(-3903). The chooser then says so in a single row and stops retrying, rather
than retrying for as long as it is open. (Seen 2026-10-04.)

## kitty: hyper+z

`kittyHandler` in `core/window-media-bindings.lua` is the hyper+z toggle for
kitty, and hyper+z is the only way kitty is ever reached. A press shows every
tab of the one kitty instance (bundle `net.kovidgoyal.kitty`; nothing else in
this config knows any other) and the next press hides it again and hands focus
back to the app you came from. There is no hyper+shift+z any more. How the
tabs are shown is decided by the global `kitty_hotkey_mode`: `"panel"`, the
default, or `"window"`. It follows the usual `x = x or default` pattern, so a
file that loads earlier can set it before this one runs.

In panel mode every tab lives in a kitty *panel* OS window, which floats over
whatever is in front, fullscreen apps included. The main kitty creates it for
itself over remote control, with `kitten @ launch --type=os-panel --os-panel
edge=center --os-panel layer=top --os-panel focus-policy=on-demand
--os-window-class kitty-panel --dont-take-focus`; kitty recognises it by
`wm_class` `kitty-panel` in `kitten @ ls`, and Hammerspoon as kitty's only
non-standard window.

The remote-control side lives in `core/kitty-panel.lua`, as
`kittyPanelShow(label)` and `kittyPanelHide(label)`. Nothing there blocks,
and nothing needs the garden or zsh. There are two paths:

- The **fast path** speaks kitty's remote-control protocol straight to its
  socket through `hs.socket`: one `ESC P @kitty-cmd <JSON> ESC \` message
  each way, with the payload fields documented in `rc_protocol.html` inside
  the kitty bundle. The panel state comes from
  `configFiles/kitty/kitty_panel_state.py`, a no_ui kitten that the RC
  `kitten` command runs inside kitty: it reads only ids from kitty's tab
  managers and answers `{win, active, firstTab, strays}` in about 100 bytes
  and 2 ms. A show is then `resize-os-window` with `action=show` on `win`,
  and `focus-window` on `active`; a hide is `resize-os-window` with
  `action=hide`. Measured 2026-09-30 on real presses: a show in 57 to 92 ms,
  most of it kitty ordering the window in and macOS activating it, and a
  hide in 8 to 37 ms.
  `ls` is not used here because it reports every matched window's
  foreground processes. With hidden tabs (`docs/kitty-tab-hide.md`), each in
  a hidden OS window of its own, even a two-window `ls` came to 635 KB,
  which took kitty 40 ms to produce and `hs.json.decode` 100 ms to decode on
  every press. The protocol version sent is the installed kitty's own (kitty
  refuses a newer client), cached per kitty process, because reading it
  from the bundle takes 7 ms.
  A fast-path call waits 2 s for a reply, or 8 s once kitty has accepted
  the connection: a kitty that has sat hidden for a while is largely
  swapped out, and its first reply can take seconds (2.2 s seen on
  2026-12-02, with swap nearly full). Falling back at 2 s made that press
  take 9 s, because the slow path's `kitten` processes had to be paged in
  too. A show still running after 0.4 s puts up a "waking kitty…" alert.
  Why kitty gets swapped out, and what else helps, is in the notes under
  `~/notes/public/subjects/tools/CLI/terminal emulators/Kitty/hotkey window/performance.org`.
- The **slow path** handles everything else: no kitty, no panel yet, stray
  tabs to fold in, or any fast-path error. It uses only kitty's documented
  `ls` output, so it keeps working even if a kitty update breaks the
  kitten. Each step is an async `hs.task` on
  `/Applications/kitty.app/Contents/MacOS/kitten @ --to <socket>`, killed
  after 10 s so a wedged kitty cannot pile tasks up. Its panel state comes
  from the full `kitten @ ls`, piped through `jq` in a small `/bin/sh`
  wrapper, which reduces it to about 50 bytes (`win`, `active`, `firstTab`,
  `strays`). The full `ls` is 657 KB for 13 tabs, almost all of it
  `foreground_processes`. The stock `hs.task` cannot take that: it collects stdout
  only after the child exits, so a child writing more than the 64 KiB pipe
  buffer blocks forever (measured with Hammerspoon 1.1.1; the first version
  of this file hung on every press). A show this way took about 120 ms,
  mostly three launches of `kitten`, a 51 MB binary that takes 16 ms to
  start.

Every show prints `kittyPanel: <label>: shown in N ms (fast|kitten: <step
times>)` to the console, with the time since the key press, and every fast
hide `hidden in N ms`, so a slowdown, or a fall back to the slow path, can be
traced to a step.

`kittyPanelShow` first makes sure there is a panel. When kitty is not running
it launches it (`open -b net.kovidgoyal.kitty --args --start-as minimized`)
and polls the socket for up to 20 s. When kitty runs but its socket is gone,
it says so in a band and stops: `listen_on` is read only at startup, so only a
kitty restart brings the socket back. When there is no panel it creates one
and hides it once: a fresh panel counts as shown for kitty while macOS has put
it on the desktop space only, so without that its first show would be a no-op
there. When it has just created the panel, which is every kitty launch, since
kitty cannot start as a panel and the startup session always opens in a normal
window first, it moves the tabs of every other OS window in with
`detach-tab`, in order, and closes the shell tab the panel was born with,
which was only scaffolding once real tabs have arrived. Windows that scripts
open later are left alone unless the Lua global `kitty_panel_fold_strays_p` is
true (default false; set it in a file that loads earlier, or from the
console), in which case every show folds them in. Nothing before the show
focuses anything: focusing a hidden panel activates kitty on the desktop space
before `show` has joined the current one. So it shows the panel with
`resize-os-window --action=show`, and only then runs `focus-window` on the
panel's active window. Only one show runs at a time, so two quick presses
while kitty is starting cannot create two panels; a 30 s watchdog frees the
key if a step never answers. `kittyPanelHide` matches a window inside the
panel by id, so it hides only the panel and a normal window is left alone.
Failures are shown in a warn band with id `kitty-panel` and printed to the
console. On the window-media side, `kittyPanelToggle` hides only when kitty is
frontmost *and* its panel is on screen (`kittyPanelShown`: kitty's
non-standard window is present and visible, one Accessibility query to kitty
alone, 1.6 ms), and shows otherwise. Frontmost alone was not enough: when a
dialog such as sudo's password prompt takes focus, the focus watcher hides
the panel, and when the dialog closes macOS hands focus back to kitty with
nothing on screen, so every press "hid" the hidden panel until another app
was focused by hand. The window level is
`macos_ns_window_layer NSFloatingWindowLevel + 1` in
`configFiles/kitty/kitty.conf`, level 4: above every window in a space, below
Spotlight at 23 and Handy at 25. 3 never came up over a fullscreen space. It
applies only to panels created after the config is loaded.

With more than one display, the panel shows on the screen named by the Lua
global `kitty_panel_screens`, a `core/screens.lua` spec resolved at every
show (`false` leaves the panel wherever kitty put it). kitty names a panel's screen by `output-name`,
which on macOS is the screen's localized name, the same string as
`hs.screen:name()`; `kitten panel --output-name list` prints them. A new
panel gets `--os-panel output-name=<name>` at creation. An existing one gets
`resize-os-window --action=os-panel --incremental output-name=<name>`
before every `show`, even when it should be on that screen already. Over the
socket that is the payload `{action: "os-panel", incremental: true, os_panel:
["output-name=<name>"]}`, captured from `kitten @` on a fake socket, and it
costs one call of 1 to 4 ms. The first version skipped the call when the
wanted screen was the one it had last asked for, and that record went stale
whenever something else moved the panel: hyper+shift+; over Accessibility, or
a display change. kitty 0.48.2 applies such a config without comparing it to
the stored one, so a move to the screen the panel is on just lays it out
afresh. A failed move is printed to the console, not banded. The panel is
still shown, and the fit below then sets it to the wanted screen over
Accessibility, behind kitty's back, until a later show's move gets through.

Showing the panel over a fullscreen Space activates kitty, and macOS then
hands the active display (the lit menu bar, where Maccy opens) to any other
display that shows a desktop Space. So when the Lua global
`kitty_panel_decor_p` is on, hyper+z first covers every other screen sitting
on an empty desktop with Screen Decor (`core/screen-decor.lua`), a fullscreen
window painted with that screen's desktop picture, gives focus back to the
window you were in, and only then shows the panel, on the screen resolved
before the cover (`screen_decor_cover_with` can bring forward an app already
fullscreen on that screen instead). The first cover after login launches the app; later ones
cost a Space slide on the covered screen, and only when it has gone back to
its desktop. See "Which display macOS counts as active" in
`docs/multi-monitor.md`.

kitty answers ok to a name it does not know, and leaves the panel on the
screen under its centre (`screen_for_name` in kitty's `cocoa_window.m`). A
kitty running since before a display change can hold an outdated name, since
it updates its monitor list in place and keeps the old names. So the state
kitten (`configFiles/kitty/kitty_panel_state.py`) also reports the panel's
stored `output` and the `monitors` kitty knows, and a show whose wanted name is
not among them prints `kitty knows no screen named ...`. Two identical
monitors share a name; which of them kitty picks then is untested. kitty's
help says that on Wayland the output can be set only at creation; on macOS
kitty re-reads it at every layout.

Shown on the laptop after living on the 1920×1056 monitor, the panel came
out 1920×1056 at the laptop's origin, spilling onto the monitor (measured
2026-10-02 with a runtime probe, kitty 0.48.2). kitty's layout takes the size
from the screen it picks, so it either laid the panel out against outdated
screen data or was never asked to, because the old record said the panel was
on the laptop already; which of the two is unknown. Sending the move on every
show covers the second. For the first, after every show that sends the panel
to a screen (whenever `kitty_panel_screens` resolves to one), `kittyPanelFit`
checks the panel against
the frame kitty's own layout gives an `edge=center` panel
(`kittyPanelFrameOn`: the screen's whole width, from the bottom of the menu
bar to the screen's bottom edge, over the Dock) and sets it over
Accessibility when it is off by more than `kPanelFitSlack`. The check reads
the panel's bounds from the CoreGraphics window list and asks kitty nothing
unless the panel is off: reading them over Accessibility took 10 to 85 ms
right after a show (measured 2026-10-03), while kitty was busy drawing. It
runs once the panel is up and focused, so it never delays either. The console
says `fitted the panel to <screen>: <old> -> <new>` when it worked, and `could
not fit` when the panel did not take the new frame. Whether kitty's borderless
panel accepts a frame this way, and keeps it, is not measured yet; if it does
not, the fallback is to recreate the panel on the new screen, which means
moving its tabs out and back in.

hyper+shift+; on the shown panel moves it to the next screen through kitty
(`kittyPanelMoveTo`, registered in `Screens.moveHandlers`). An Accessibility
move would leave kitty's stored name behind, and kitty would put the panel
back on that screen at its next re-layout (a display, DPI or font-size
change). The move hides the panel and shows it again on the new screen,
rather than moving it while shown, for the reason in the next paragraphs.

**Which Space the panel joins.** kitty marks the panel `CanJoinAllSpaces`
but not `FullScreenAuxiliary`, so on its own it never appears over a
fullscreen app. Its show (`_glfwPlatformShowWindow` in kitty's
`cocoa_window.m`, the same in 0.48.2 and in master on 2026-10-03) works
around that by adding the panel to one Space, `CGSGetActiveSpace()`, the
focused Space, which Hammerspoon reads as `hs.spaces.focusedSpace()`. With two
displays that goes wrong in three ways, all measured 2026-10-03:

- The panel comes up only when the focused Space is on the display the panel
  is on. Shown onto the laptop while the monitor's Space was focused, it
  stayed off screen.
- A shown panel moved to the other display with `output-name` lands in that
  display's desktop Space, behind the fullscreen Space the display is
  showing. The fit's Accessibility move across displays does the same. A
  forced `hs.spaces.moveWindowToSpace` into the fullscreen Space answered true
  and changed nothing.
- kitty counts a panel in a Space that is not showing as visible, and answers
  ok to a `show` of a visible panel without doing anything
  (`toggle_os_window_visibility` in kitty's `glfw.c`). Once lost this way,
  every hyper+z "showed" the panel and nothing appeared, until the user went
  to that Space through Mission Control. That was the "pressed hyper+z a lot
  of times, kitty was not shown" report.

kitty has no option, remote-control argument or kitten that sets the
collection behaviour or picks the Space. So `kittyPanelShow` now:

- hides the panel before every show. kitty skips that for a hidden panel, and
  it makes a lost one showable again;
- for a move, focuses the front window on the new screen first and waits
  until `hs.spaces.focusedSpace()` is that screen's Space
  (`kittyPanelFocusSpaceOn`). On a screen with no window this cannot work;
  the show goes ahead and the check below takes over;
- after the show, checks that the panel is on screen (`kittyPanelAfterShow`),
  and checks again after a moment when the fit had to move it, since kitty
  sometimes lays the panel out at the new screen's size but on the old
  screen. A panel that is not on screen is put right by
  `kittyPanelRepairSpace`: into a desktop Space with
  `hs.spaces.moveWindowToSpace`, which works between desktop Spaces, and for
  a fullscreen Space by showing it once more with that Space focused. The
  console line says where the panel was and what was done.

The state kitten reports the panel's window number (`platformId`, the
`platform_window_id` that `ls` reports), which `hs.spaces` takes. While a show
is running, `kittyFocusWatcher` leaves the panel alone
(`kittyPanelShowingUntil`): the hide before the show makes kitty hand focus
back to the app it came from, and focusing a Space activates that Space's
app, and either one's watcher-hide could reach kitty after the show.

A repaired show costs a few hundred ms more than a plain one. The clean fix
is in kitty: use the current Space of the panel's own display rather than
`CGSGetActiveSpace()`, and add `FullScreenAuxiliary`. That is worth an
upstream issue, with the reproduction above.

In window mode `kittyWindowToggle` shows kitty's normal window maximized on
the `working` screen (`screens_working_policy`), and hides it on the next
press. From a fullscreen app a press switches to kitty's desktop and a second press switches back,
which is exactly what macOS itself would do with any normal window: a normal
window cannot be put over a fullscreen space, and Hammerspoon cannot move one
there, since a forced `hs.spaces.moveWindowToSpace` into a fullscreen space
returns true and does nothing (measured 2026-09-07, macOS 14.3.1, Hammerspoon
1.1.1). What it can do is evict. A kitty window can be born inside another
app's fullscreen space, because macOS parks a new window in whatever space is
active, and after that every activation of kitty jumps to that space; that was
the original "hyper+z keeps opening Telegram" bug. So before every show and
every hide `kittyEvictFromFullscreen` checks whether the window is in any user
space and, if not, moves it to `kittyHomeSpace`, the first user space of its
screen, with `force=true`, which leaving a fullscreen space requires. Between
user spaces a plain move does work and saves a space switch, so on show, when
the mouse screen's active space is a user space the window is not already in,
it is moved there.

Both modes share two things. The first is the launch: kitty quits when its
last window closes (`macos_quit_when_last_window_closed`), so "not running" is
a normal state and the key has to start it. The second is the return of focus
after a hide, which macOS will not do for you. The target is the previous
app on the screen kitty is on, chosen by `screenReturnTarget` in
`core/app-hotkeys/main.lua` with kitty left out (see "App hotkeys" above), and read
at press time, before the hide, because the activation the hide causes would
change the lists. `kittyFocusAfterHide` then carries it out through
`screenReturnFocus`, inside `pcall`. In panel mode `kittyFocusWatcher`, an
`hs.application.watcher`, also hides the panel when a non-transient app is
activated on the panel's own screen, by an app hotkey, Cmd-Tab or a click,
because an overlay cannot go behind the app you switch to. An app activated
on the other screen leaves the panel up where it is: it covers nothing there,
and hiding it took kitty off the monitor whenever focus moved to the laptop.
The app's screen is that of its frontmost window in the window list, or of its
focused window when the list has none. A panel that is up but not on any
screen (lost in a Space that is not showing) is still hidden.

Every press logs one line to the Hammerspoon console, `kittyHandler: press
(<mode>); kitty <frontmost|running|not running>; frontmost=<app>; ->
show|hide`, so a press that "did nothing" can be traced to which way it went
and what was in front. In panel mode, `kittyPanelInspect()` in the console prints the socket, the
window the fast path would use, and what the slow path's full `ls` says about
the panel (its window, active window, first tab, and how many tabs sit
outside it), with timings, without changing anything on screen. The fast
window must equal the slow `active`. From a
shell, `kitty-remote ls` piped through `jq -c '.[] | {id, wm_class, ntabs:
(.tabs|length)}'` should show one OS window of `wm_class` `kitty-panel`; with
the default `kitty_panel_fold_strays_p`, a second OS window of `wm_class`
`kitty` is a script's window and is expected to stay.
In window mode, run
`hs.inspect(hs.spaces.windowSpaces(<kitty window id>))` after a hide and check
the result with `hs.spaces.spaceType`: it must name a user space.

The panel design was reverted once today, so the day is worth recording. The
panel drew black frames for about 0.35 s on most Cmd+arrow presses, and no
setting changed that. Later the same day the normal window drew the same
frames, in the same kitty process, which by then had been through many config
reloads, panel creations and tab moves, and a kitty restart cured them; the
long-running process was to blame, not the panel, and the panel came back as
the default. The full account, with measurements, is in the notes under
`~/notes/public/subjects/tools/CLI/terminal emulators/Kitty/hotkey window.org`,
heading "Trying to Use Kitty Panel". kitty's own quick-access kitten was
rejected for a different reason: it runs as a second app bundle,
`net.kovidgoyal.kitty-quick-access`, and every per-app rule in this config
assumes only `net.kovidgoyal.kitty` exists.

## Local chooser matching

Use `ChooserSearch.new(completion)` for local lists and
`ChooserSearch.setChoices(chooser, rows)` whenever the source changes. The
shared default splits a query on whitespace and requires all terms as literal,
case-insensitive substrings across `text`, `subText`, `url`, and optional hidden
`searchText`, in any order. An
optional second constructor argument selects different searchable fields.
Punctuation has no pattern meaning and matching preserves source order.
This policy covers bookmarks, Omni Prompt, emoji, and Wi-Fi choosers.
History, tag lookup, and autocomplete retain custom query-provider behavior.

`ChooserSearch.setDynamic(chooser, fn[, key])` adds rows computed from the live
query: `fn(query)` returns rows to list before the filtered ones, or nil.
Identical row tables and rows matching the optional `key` (a field name or
`fn(row)`) are omitted from the filtered list so promoted presets do not
appear twice. The emoji layout menu uses this with `"layout"` to offer
spelling whatever word is typed without duplicating preset or remembered words.
Pass nil to remove it; it takes effect at the next keystroke or `setChoices`.

Hammerspoon's `chooser:query(value)` changes the input without firing its query
callback. When changing a query programmatically, call `setChoices` again to
refresh rows; typing and showing a chooser invoke filtering automatically.
The native `hs.chooser` API remains available for custom providers.

Run focused checks from `hammerspoon/` with `lua tests/chooser-search.lua` and
`node tests/brave-tabs.js`. Browser chooser query actions and aliases also have
`lua tests/browser-query-actions.lua` and `lua tests/browser-search-aliases.lua`.

### OmniPrompter and chooser ordering

Hyper+Shift+Z opens the global [OmniPrompter](omni-prompter.md). It supports ordered
prompt-function pipelines, Cmd+R catalog refresh and guarded copy/paste. Hyper+A
emoji choices use recent-first order. Small usage records persist in
`hs.settings` and are loaded once per namespace, with sorting/filtering in memory.
Browser Omni and OmniPrompter recalculate width at each opening: 75% of the active
display, capped at 1800 logical pixels.

Bookmark-enabled Omni variants now share recent-first ordering for successful
bookmark selections, with bookmark-file order as fallback. App/window switching
currently uses AltTab through Hyper+[ rather than an HS chooser. Its unset
`windowOrder` preference defaults to `recentlyFocused`, as defined in
[AltTab's preferences](https://github.com/lwouis/alt-tab-macos/blob/master/src/preferences/Preferences.swift).
Hammerspoon's existing app-return lists also already insert activations at the
front. These existing app/window orders are retained.

Shared choosers support Alt+P (older query) and Alt+N (newer query). Query history is bounded per chooser purpose in local hs.settings, preserves unfinished input, and is distinct from recent-choice ranking. Constructors support `historyId=false` to opt out. Remote providers register through `ChooserSearch.remote` and `ChooserSearch.onQueryChanged` so recalled input refreshes their existing results.

Recalled chooser queries leave the caret at the end, including Unicode text; query-history completion uses weak chooser references so closed temporary choosers can be collected.

Chooser lifecycle bookkeeping compares native chooser identity across Lua wrappers and keeps a strong reference only while a chooser is visible.

`hs.chooser` calls a hide callback twice for one close (measured 8 ms apart,
after the window is gone). Register cleanups that delete hotkeys through
`ChooserSearch.onHide(chooser, fn)`, which runs `fn` once per opening.

Shared choosers also page with Alt+Up and Alt+Down. While one is visible, the
key is replaced by a native Page Up or Page Down, so the step is whatever
`hs.chooser` pages by (ten rows here, even for a `rows(15)` chooser) and Page
Up from the first row wraps to the last. A key stays with its owner when an
enabled Hammerspoon hotkey is bound to it (`hs.hotkey.getHotkeys()`), when
macOS assigns it system-wide (`hs.hotkey.systemAssigned`), or when the
constructor passes `pageKeys=false` or `reservedPageKeys={up=true}` /
`{down=true}`. Native checks on the emoji chooser, a remote chooser and a
temporary ⌥Down hotkey passed on 2026-10-26.

Since 1.8.0, ⌥Up, ⌥Down, ⌥P and ⌥N are `hs.hotkey`s that the lifecycle hook
binds when a shared chooser opens and deletes when the last one closes, the
same pattern as the Tab bindings in `core/choosers.lua`. The conflict checks
above run at bind time. Before that, a keyboard eventtap ran permanently, so
every keystroke in every app waited on Hammerspoon's main thread, and a
callback that threw dropped the key. Until 1.7.1 one did: a deleted chooser
made every ⌥Up/⌥Down raise there, so Emacs never received `M-<up>`
(`org-metaup`). A hotkey has the mirror-image risk: one left bound by a missed
close would swallow its key everywhere. So a hotkey that fires while no shared
chooser is visible unbinds them all and re-sends its key to the focused app.

`hs.chooser` strips its metatable both in `delete()` and in its finalizer, but
the weak key in the chooser table survives: after a `delete()` until the
caller drops its reference (`brave/omni-prompt.lua` keeps `O.chooser`), after
garbage collection for one more GC cycle (Lua 5.4 clears weak keys of
finalized objects a cycle late; measured live: 5/1 live/dead after one
`collectgarbage()`, 5/0 after two). Indexing such a key throws, so the key
handlers skip it and drop it from the table.
