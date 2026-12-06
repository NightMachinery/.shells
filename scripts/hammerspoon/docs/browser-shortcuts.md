# Shared browser shortcuts

The auto-loaded browser controller applies the same Omni query actions to Brave,
Chrome, Edge, Safari, Arc, Dia and Firefox. Chords are enabled only while a
registered browser is frontmost. Other applications keep their own bindings.
`BraveShortcuts` remains the Brave console alias; `BrowserShortcuts` owns the
per-browser controllers. Existing private Omni variant settings apply to every
browser. See [Omni configuration and magics](brave-shortcuts.md).

## Chords and chooser behavior

- Cmd+. opens Omni, Cmd+, opens the bookmark variant, Cmd+/ creates a native tab.
- Cmd+Shift+/ opens native tab search where exposed; Safari uses Tab Overview,
  Firefox uses the native tab-list button. Missing native controls report an
  error; Omni remains available. Arc/Dia depend on their native menu/toolbar UI.
- Cmd+N/Cmd+M cycle older/newer tabs by recency. Brave handles the first
  key-down immediately through its native Ctrl+Tab shortcut. Opposite
  steps still pending within that Cmd hold cancel. Other browsers learn
  selections from Accessibility notifications and keep
  a frozen cycle until Cmd is released. Their MRU is in memory for this HS run;
  tabs not yet observed fall back to strip order. Cycles stay within one window.
- Cmd+Up/Down move through the tab strip; Cmd+Left/Right use native page history.
- Cmd+B presses Bitwarden's native toolbar/extension control if installed and
  exposed. It never forwards the conflicting browser/page chord.
- Alt+P/Alt+N recall accepted chooser queries. Query history is separate from
  browsing history and result recency. Moving past the newest entry restores
  unfinished input. Recalled Unicode text has a caret at its end.
- Every fresh Omni opening resets Tab's mode to New tab. Tab toggles this session
  to the short `↺ Replace` label. Help-prefix continuation retains its session.
  Only the input turns orange; result titles, subtitles and shortcut hints keep
  their normal colors. An orange badge or border remains an alternative, not a
  selected replacement for the current indicator.

Modified Enter, strict leading magics, combined destinations, literal whitespace
AND matching, aliases, recent bookmarks and adaptive 75% width are shared.
Shift+Enter uses Google, Cmd+Enter ChatGPT, Alt+Enter Gemini Neon High,
Ctrl+Enter Claude, and Ctrl+Shift+Enter Google Web. Tab replacement options are
captured before deferred submission.

## Standalone Brave Cycle

Brave Cycle is an optional macOS app for Cmd+N/M in Brave. It works with
Hammerspoon quit. With both apps running, Hammerspoon gives up just these two
shortcuts once the Swift app has a working keyboard event tap and permission
to control Brave. Quitting Brave Cycle from its ⇄ menu restores the bindings.
Starting the app is the opt-in. Building it installs no login item or extension.

From the scripts directory, build it once and open it when you want to try it:

```sh
macos/brave-cycle/build.sh
open "$HOME/Applications/Brave Cycle.app"
```

Allow Accessibility for the app, reopen it if prompted, then focus Brave
and allow Automation. The app is ad-hoc signed by default. To use your own
signing identity, set `BRAVE_CYCLE_SIGN_IDENTITY` before building. For an
update, quit the app, build to a fresh destination and replace the old copy.
To check permissions and read just the current tab count from a shell:

```sh
"$HOME/Applications/Brave Cycle.app/Contents/MacOS/BraveCycle" --check
```

Each Cmd hold freezes the window's order, starting at its active tab. The
first N immediately queues a switch. NNN visits three other tabs when at
least four are available. NNMM returns to the start in a stable window.
Only opposite steps still waiting to run cancel. Releasing Cmd records
the final selection. Observed tabs precede unvisited tabs, which follow
strip order. The app keeps the order in memory for the Brave process.

The app reads IDs on a worker queue after focus changes, mouse clicks and
browser shortcuts. Typing ordinary text and leaving Brave idle schedule no
periodic reads. Several changes within 35 ms may yield only the last
selection. A tab activated by browser automation can also escape observation.
Each switch checks the expected front window, active tab and target ID.
A missed observation can trigger a fresh snapshot. Closing or moving a tab
mid-cycle can end that gesture. Brave's scripting API selects by index, so a
simultaneous strip mutation can still race a switch; the app checks the
active ID after the write.

For off-screen regression and timing checks, compile each test separately
from the repository root. The headless test launches a disposable child
profile and uses only its four tabs. With existing input permissions,
`--input` also feeds synthetic key events into the production keyboard callback,
checks the active ID after each switch, and samples idle CPU and wakeups in
the test process with the event tap attached to the child. Physical keyboard
routing and compositor paint require a desktop test.

```sh
src=macos/brave-cycle
xcrun swiftc -O "$src/Cycle.swift" "$src/tests/main.swift" -o "$TMPDIR/brave-cycle-unit"
"$TMPDIR/brave-cycle-unit"
xcrun swiftc -O "$src/Cycle.swift" "$src/Brave.swift" "$src/tests/transport/main.swift" -o "$TMPDIR/brave-cycle-events"
"$TMPDIR/brave-cycle-events"
xcrun swiftc -O "$src/Cycle.swift" "$src/Brave.swift" "$src/Keys.swift" "$src/tests/headless/main.swift" -o "$TMPDIR/brave-cycle-headless"
"$TMPDIR/brave-cycle-headless" --input
```

## Native adapters and safety limits

Chrome/Edge share Chromium's scripting dictionary and stable tab IDs with Brave.
Arc has read-only `activeTab` plus `select()`; Dia uses `focus()`. Their selection
commands are refused after the browser loses foreground focus. Have an existing
Arc/Dia window open before using scripted query destinations. Browser settings
and extension availability remain browser/profile-specific.

Safari exposes no documented tab ID. Its adapter resolves a window-plus-URL
identity again for every action, follows reordering, and refuses duplicate URLs
or navigation that makes a saved identity ambiguous/stale. This can cancel a
pending query after an initial redirect, or prevent selection/replacement of
identical-URL tabs; reopening Omni refreshes the list. It avoids blindly acting
on a saved tab number. Native tab groups are those exposed by Safari's current
scripting window, not a separate inventory of inactive tab groups.

Firefox has no native tab/DOM scripting dictionary. Its adapter retains native
Accessibility tab elements, skips webpage content while listing tabs, and uses
Launch Services for background new-tab URLs. It uses accessible windows, with a
focused-window fallback if macOS exposes an empty application window list.
Only selected tabs expose verified URLs; other open tabs can be searched by
title. Bookmark reuse therefore covers verified selected URLs, not guessed URLs
for every background tab. Safe native replacement is unavailable in Firefox:
choose New tab instead. The adapter refuses uncertain new-tab identity and never
sends a prompt in that case. It waits for initial navigation before native chat
submission and cancels if tab/application ownership changes.

macOS Automation permission is required for each scripted browser. The owner
must approve its system prompt. The code never grants that permission or enables
JavaScript from Apple Events. Where already enabled, the first real DOM request
detects support, with independent per-browser 72-hour negative caches reset by
HS reload. Native fallback requires the browser to remain focused. Unsupported
or ambiguous send outcomes are not retried. Gemini submits only after confirming
Neon High; a different account may lack that model.

## History and performance

The existing authenticated helper keeps separate browser indexes; see
[browser history sources](browser-history.md). Disabled chooser sources do no
I/O. Bookmark/alias metadata caches and query-result generations are preserved.
MRU observation is event driven: no continuous AppleScript polling. Chooser query
history is cached in memory and persisted locally on acceptance, bounded to 100
entries per chooser purpose. Browser instances share a purpose's input history;
`historyId=false` opts a chooser out. No queries, clipboard values or history
records are written to logs or source control.

Cmd+. accepts typing while tab discovery runs. The browser session's last successful tab snapshot and the
local bookmarks populate the first results. The chooser reuses the lowercase
search index as you type. The Chromium bridge reads the window ID once per
window. On one Mac, seven live Brave openings took 255 ms median before these
changes (247 to 271 ms) and 43 ms after (28 to 66 ms). This timed the shortcut
handler until Hammerspoon reported the chooser visible. Keyboard dispatch,
display scanout and fresh tab arrival are outside that measurement.

For Brave, an extension could maintain a current tab list between openings
with tab events. That could surface newly opened or renamed tabs sooner
and require installation per profile plus a local bridge to Hammerspoon. A
resident Swift helper could move slow browser calls off the Hammerspoon thread.
A Swift UI that still waits for a fresh browser snapshot would retain that wait.

## Verification

Focused Lua/Node fixtures cover native dictionary differences, Safari URL
identity and ambiguity, Firefox AX identity and webpage boundaries, browser
scope, MRU cycling/release, asynchronous source isolation and existing DOM/native
submission guards. Native background-open checks preserve the foreground app and
track disposable fixture identities for cleanup. See the test scripts under
`hammerspoon/tests/`; the history helper also has Go race and schema tests.

Live Safari checks also cover foreground-preserving batch opens, selection, strip
navigation, replacement, bookmark reuse, stale-identity rejection, Cmd+. Omni
with URL matching and fresh New-tab mode, native Tab Overview and native New
Tab. The guarded ChatGPT fallback was exercised: navigation changed the saved
URL identity, so it cancelled. A completed Safari chat send has not been verified.
These checks do not establish account/model or extension availability.
