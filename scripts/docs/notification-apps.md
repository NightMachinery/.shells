# Dedicated macOS notification apps

Night Mail, Agent Bells, Agent Done and Agent Desk use separate signed application bundles,
with their own icons, notification permissions, alert styles, and dismissal
boundaries. They share `macos/notification-apps/build.py`, the launcher, and the icon renderer.
The system/Homebrew terminal-notifier installation is untouched.

## Installation

- Email setup, `~/doom.d/email/install-night-mail.zsh`, automatically installs
  `~/Applications/Night Mail.app` before starting the sync LaunchAgent.
- `notif-app-install agents` installs `~/Applications/Agent Bells.app`. The first
  agent desktop notification also installs it when missing. Hooks on other
  operating systems retain their existing behavior.
- `notif-app-install done` installs `~/Applications/Agent Done.app`, used by
  `agent-done` for clickable report notifications. Its first alert also installs
  it when missing. Its original emerald icon shows a report with a checkmark.
- `notif-app-install desk` installs `~/Applications/Agent Desk.app`, used by
  agent-desk for questions and notices; its amber icon shows an inbox tray. See
  [agent-desk.md](agent-desk.md).
- `notif-app-install <mail|agents|done|desk> --check` verifies
  the signature and build inputs, and queries macOS notification authorization.
  Checks run through LaunchServices in the Aqua login session and use a result
  receipt, so a successful `open` launch is not mistaken for permission success.
  Authorization codes: 0 not determined, 1 denied, 2 authorized, 3 provisional,
  4 ephemeral. A nonzero command exit means something needs attention.

The first installation requests notification permission and posts a silent setup
notification, respecting Do Not Disturb. Allow the relevant app in System
Settings → Notifications. Each app can use different banner or
alert styles. Installation cannot approve the macOS permission prompt for you. Apple records
that decision and does not prompt again on subsequent authorization requests;
a denied app must be enabled in System Settings. The bootstrapper requests
permission after a first install or rebuild, refreshes the app's source identity,
and reports failures without blocking mail sync. It does not change Focus or
system banner/alert preferences.

Requirements: Python 3.9+, macOS 10.14+, and Apple's Command Line Tools (`clang`,
`xcrun`), plus the system `curl`, `sips`, `iconutil`, and `codesign` tools. The
current host already has these. No administrator access is needed.

Source is downloaded on demand from terminal-notifier's pinned 2.0.0 archive,
verified against a checked-in SHA-256, and cached under
`~/.cache/night-notification-apps/`. Subsequent installs work offline. The app
records hashes of all build inputs and is reused when current; rerun installation
after pulling changes to rebuild it. Builds are serialized. Rebuilds happen in a
staging directory, and compilation/registration failure preserves the previous
app. An unrelated app at the destination is never replaced. Ad-hoc signing uses
a stable designated bundle identifier requirement, so an ordinary rebuild does
not change identity to a new executable hash.

Normal delivery, listing, and dismissal use Apple's `UserNotifications` API.
Successful posting means macOS accepted the request, not that a banner appeared:
Focus and the user's notification settings still decide presentation. The older
`NSUserNotification` service can reject requests even when the current API
reports authorization, producing delivery timeouts. Only explicit DND bypass
retains that legacy upstream delivery path. Removal handles both APIs within the
selected app identity. Modern notifications use the group as their request ID,
so dismissal and replacement address the same alert. Unsupported optional image
attachments are omitted rather than preventing a text alert.

The nib-free launcher removes the stock Terminal sender override, so macOS uses
the real bundle's icon and identity. It also removes upstream's logging of
notification contents on click, and replaces its shell `-execute` click command
with the argv `-onClick` described below. Original envelope and terminal artwork is drawn
locally from vector source, along with Agent Done's report/checkmark artwork;
no third-party app artwork is redistributed.

## Notification content

Mail alerts use the subject as title, sender as subtitle, and a bounded multiline
body preview. Agent bells use the session/task as title, project/agent as subtitle,
and the actual event text as body. Constant app names do not occupy the title.
Agent Done uses the task as title and a single “Codex · View report” body line,
with no path, extra glyph, subtitle or attachment. Its icon identifies the app.
The common shell gateway accepts `notif_title`, `notif_subtitle`, and `notif_body`
for callers that have structured context; generic calls keep their previous
behavior. Content changes preserve per-app grouping and dismissal boundaries.

## Click actions

`-onClick '\["/absolute/program","arg",...]'` attaches an argv, as a JSON array
of strings, that the app runs when the user clicks the alert. The leading
backslash keeps `NSUserDefaults` from parsing the value, as with the other
options. The argv runs directly, never through a shell, with standard streams on
`/dev/null` and launchd's environment, so the program must not rely on the
caller's `PATH` or shell functions. Upstream's shell-string `-execute`,
`-activate`, and `-open` are not supported. A click on an alert without
`-onClick` only dismisses it.

macOS launches the app to deliver a click. An argument-free launch is therefore
treated as a click: the app waits for the response, runs the action, and exits
when the action does, within the usual eight-second bound. Modern alerts carry
the action in their `userInfo`; legacy DND-bypass alerts get the same through a
patch to upstream's posting code (untested where the legacy service rejects
posting outright, as on the development host). Night Mail uses this to open the clicked mail
in Emacs; Agent Bells does not set it.

The shell gateway accepts the array `notif_on_click=(/absolute/program arg ...)`
and handles JSON encoding and the leading backslash. Agent Done uses the absolute
installed Zsh path with `-c 'h-agent-done-open-report "$1"' agent-done
/absolute/report.org`. The helper calls `zopen`, keeping the filename out of
shell code. The installed shell supports the modules required by startup;
Apple's `/bin/zsh` does not. Hammerspoon supplies the front-app cache used by
the existing Emacs focus step, avoiding a System Events permission prompt for
Agent Done. Both completion and archive failure alerts open the report.
See [agent-done.md](agent-done.md).

## DND and identity

`notif-os` respects Do Not Disturb unless `notif_ignore_dnd_p=y`. Only
`timer` (and `alarm-at`, which runs it) sets that by default. Mail enables
bypass only through `bypass_dnd: true` in its JSON settings. Agent bells accept an explicit
`notif_ignore_dnd_p=y bell-claude` (or `bell-codex`) call. Agent Desk never
bypasses.

Since about 2026-11-11 the bypass delivers nothing on mb2's macOS: the app
waits for a delivery that never comes and exits 4. `notif-os` then posts
again without it, so Focus may hold the notification but it is not lost.

Optional bypass uses terminal-notifier 2's private `_ignoresDoNotDisturb` API.
Newer terminal-notifier versions ignore the corresponding option, which is why
this helper pins 2.0.0. This is best effort and depends on macOS compatibility; a rejected legacy
connection can also prevent bypass delivery. Such failures remain nonfatal.
macOS Focus allowlists and notification settings can also affect what is shown.

`notif_app=agents`, `notif_app=mail`, and `notif_app=done` select the dedicated
identities for `notif-os` and `notif-os-remove`. The default remains the generic notifier for
unrelated shell notifications. The generic notifier prints its help, and posts
nothing, when the message is empty, so `notif-os` moves a lone title into the
message and refuses when both are empty. `notif-os-dismiss-agent` clears only Agent Bells'
delivered desktop notifications. It does not stop a ringing job, remove a queued
Telegram escalation, or touch mail or Agent Done. Per-session acknowledgement
still cancels the individual agent's notification and its Telegram escalation.

Email uninstall remains LaunchAgent-only and preserves apps and settings. To
remove an unused app, delete its bundle from `~/Applications` manually.

## Verification

Run `python3 "$NIGHTDIR/macos/notification-apps/test_build.py"` and
`zsh -c 'source "$NIGHTDIR/zshlang/tests/notification-apps.zsh"'` for hermetic
bootstrap and routing tests. These never send desktop or Telegram notifications.
The email repository has a real-notmuch integration suite using a synthetic
mailbox and a fake notifier.
