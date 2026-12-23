# Resuming an agent when its usage limit resets

`zshlang/auto-load/others/agent-usage.zsh` is the half of the rate-limit
handling that does not care which agent hit the limit: a one-shot background
job, armed for the reset, that waits for the time to come and then either
tells you or types `Continue.` into the sessions you picked when you armed it. What it does *not* know is
where the reset time comes from. Each agent supplies that and hands the
deadline over:

- Claude Code reads it from the usage endpoint, per profile;
  `docs/claude_code_usage.md` covers the windows, the roles and the entry
  points (`cck`, `cct`, `ccfront` and their profile variants).
- Codex reads it from `codex-status --json`; `docs/codex_status.md` covers
  `codex-status-notify` and `codex-status-auto-continue-fz`.
- Antigravity reads it from `agy-status`, which asks `agy -p /usage`;
  `docs/agy_status.md` covers `agy-status-notify` and the
  `agy-status-auto-continue-*` variants.
- Anything else, and any agent whose own reset time you do not trust, goes
  through `agent-usage-auto-continue-at <when>`, where you name the time yourself.
- A reset that may come early or unannounced, as Codex's do, goes through
  `agent-usage-reset-wait`, which waits on measured usage instead of a time.
  See "Waiting for a measured reset" below.
- A session can also arm itself ahead of time with the shared `/auto-continue`
  skill: a watcher per account polls the usage and, once it is blocked, arms
  this job with the registered sessions' own targets preset, no picker.
  `docs/agent-auto-continue.md` covers the registry, the watcher and the hooks
  that make it check sooner.

That list is where the per-agent deadline sources are enumerated; the linked
docs say how each one is read and reduced to a single time.

Where the [agent-quotas](https://github.com/NightMachinery/agent-quotas) daemon
answers, `claude-code-usage`, `codex-status`, `agy-status` and `agent-status`
read its cache instead of calling the providers themselves (same reports and
JSON), so every reader above gets its deadline from one poller per account. The
armed jobs and watchers described here are unchanged; the old readers remain the
fallback on a host without the daemon.

The names follow one rule: `auto-continue` is anything that waits and resumes
later (every entry point above), `continue` resumes now. The `continue` ones
are `agent-continue-kitty-fz`, `agent-continue-tmux-fz` and
`agent-continue-paseo-fz` (alias `paseo-continue-fz`): the same pickers and the
same delivery as an arm, sent at once. The Paseo picker offers only the agents
stopped at a usage limit whose seat has quota left for their model now,
subagents included (`paseo-auto-continue-stopped --usable`: one usage check per
seat and model family; an agent whose seat is still blocked is for `ccp`).
Archived agents never appear. `-a` or `--all` offers every root agent. The
kitty picker drops its `frontmost` row, since the frontmost window is the
terminal you are typing in. A target that cannot be reached (an agent already
running, a pane that no longer holds an agent) is reported and the rest still
get their message; the exit status is 1 if any failed.

The shared entry is `h-agent-usage-arm <session> <reset-epoch> <msg>`.
Everything below is what happens once it has been called.

## Arming

The job is a tmux session made by `tmuxnewsh2`, named after the function that
scheduled it minus the `h-`, so what `tmux ls` shows and what you called line
up. That name is also the lock. `tmuxnew` kills the previous session's
processes before creating the replacement, so re-arming *replaces* the pending
job rather than stacking a second one, and exactly one thing happens per
reset. No marker file, redis key or pidfile is needed, and the bookkeeping
cannot drift from whether the job exists: the deadline, the action and the
targets are recorded as options on the session itself,
`@agent_usage_arm_deadline`, `@agent_usage_arm_action` and
`@agent_usage_arm_targets`, and vanish with it. The autoname hooks are
switched off on that session, because the name is how the job is found and
re-armed, and the agent it resumes must not rename it out from under the next
arm.

The tmux server is independent of BrishGarden, so `brishz-restart` does not
silently disarm anything. A reboot does, and the next report re-arms.

Arming adds the grace period to the reset time and refuses a deadline that is
already past, which is what stale usage data looks like. The target picker runs
only once the job is actually going to be armed, so a report that changes
nothing never puts a picker in your way; presetting `agent_usage_arm_targets`
(space separated, `kitty:95 tmux:%3 frontmost`) skips the picker altogether,
which is what makes the whole thing callable from a script or a test.

Since `~/.tmux.conf` sets `remain-on-exit` globally, a job that has fired
leaves its session behind holding a dead pane with its report on screen. The
status helper reports that as already fired -- which is also how to check
whether a notification went off while you were away -- and the next arm, or a
cancel, clears it.

## Waiting

The job polls the wall clock every `agent_usage_arm_poll_s` seconds instead
of issuing one long `sleep`. A suspend skews a single five-hour sleep by however
long the lid was closed; a poll notices on wake that the deadline has passed
and fires at once.

It fires a little after the reset rather than on it, so the endpoint has
actually flipped by the time the job claims it has. The margin is
`agent_usage_arm_grace_s` when the action is a notification and
`agent_usage_continue_grace_s` when it is a resume, and the second is
deliberately the longer of the two: an early notification is harmless, an
early resume is spent on a session that is still blocked. The manual
`agent-usage-auto-continue-at` adds no grace at all, since there you named the
time.

Notifications go out through `notif` under one fixed `notif_group`, so a
repeat replaces the previous one instead of piling up in Notification Center;
`docs/bell-auto.md` has the mechanics.

## What it does when it fires

`agent_usage_arm_action` is `notif`, a notification saying which limits
reset, or `continue`, which additionally types `agent_usage_continue_text`
into each recorded target and then notifies with what it managed to reach.

### Targets

A target is one of four kinds, and the kind decides how the text is delivered:

- `kitty:<window-id>` -- typed into that one kitty window with `kitty @
  send-text --match id:<n>`. No focus stealing, no global keystrokes, and it
  does not care which window is frontmost or whether the display is asleep.
  `send-text` documents that it "always succeeds, even if no text was sent to
  any window", so its exit status proves nothing; the window is looked up in
  `kitty @ ls` first, otherwise a tab closed during the wait would swallow the
  resume while the job reported success.
- `tmux:<pane-id>` -- typed into that pane through `tmux-pane-send-text`,
  which sends the text with `send-keys -l` and then a separate `Enter`, so the
  text can never be parsed as key names. It fails when the pane is gone or
  `#{pane_dead}`, and that check has to be explicit because `remain-on-exit`
  is global here: a pane whose process has exited is still a perfectly valid
  `send-keys` target, it just types into nothing. On top of that the fire path
  requires the pane to still host a *live agent* -- it recomputes
  `h-agent-session-tmux-panes` and insists on membership -- so a session that
  finished during the wait never gets `Continue.` typed into the shell that
  replaced it.
- `codex:<thread-id>` -- queued with `codex queue --thread <id> --message`.
  Codex accepts a message for a thread by name, so this path needs no window,
  no focus and no awake display, and it cannot land in the wrong place. Both
  pickers prefer it whenever the chosen session is a Codex one.
- `paseo:<agent-uuid>` -- sent with `paseo send <id> --prompt <text>
  --no-wait --json --home <home>` to the local Paseo daemon, with
  `PASEO_AGENT_ID` removed from the environment, so a job armed from inside a
  Paseo agent is not passed on as the sender. Like the Codex path it needs no
  window, focus or awake display. At fire time `paseo inspect --json` must
  show the agent unarchived, not `running` (then someone already resumed it)
  and with no pending permission request (then it is waiting on you, not on
  the quota); otherwise it counts as unreachable and nothing is sent. A remote
  `PASEO_HOST` is refused at arm and at fire time.
- `claude-bg:<session-id>` -- a Claude Code session started with `claude
  --bg`, or backgrounded from the agent view (`claude agents`). It runs under
  a pty host with no terminal of its own, so there is no pane or window to
  type into, and Claude Code offers nothing that delivers a message by id.
  What it does offer is `claude attach <id>`, which opens the session's
  prompt in whatever terminal runs it. `h-claude-code-bg-send-text` makes
  that terminal a scratch tmux session under the session's own config home,
  waits for the prompt marker, types through `tmux-pane-send-text`, sends
  Ctrl+Z (attach's own way back to the shell) and kills the scratch session;
  the background session runs on regardless. It refuses when `claude agents
  --json` no longer lists the session as a running background one.
- `frontmost` -- typed wherever the keyboard focus happens to be, through
  `hs-type-continue`, a global synthetic keystroke with no window targeting.
  It first wakes the display via `hs.caffeinate.declareUserActivity()` and
  pauses a beat: `displaysleep` on this machine is the same length as the idle
  threshold below, so by the time the job fires the screen is asleep, and the
  first synthetic keypress would otherwise be eaten waking it, typing
  `ontinue.` instead. It exists because a session outside kitty and tmux
  cannot be reached any other way, and it is never the default, since with
  several agents, a browser and a chat app open, blind typing can send
  `Continue.` as a chat message.

Every unreachable target degrades to a notification naming it. What
`Continue.` cannot do is pick its own target: all of an agent's sessions share
one rate limit, so "the session that was blocked" is ambiguous by
construction, and the target has to be chosen, not guessed.

### Choosing targets at arm time

`agent_usage_continue_via` names the mechanism, and the mechanism decides the
picker. The split is by *how the text gets there* rather than by agent,
because that is what actually differs: a Claude session in a kitty tab and a
Claude session in a tmux pane are the same conversation reached two ways, and
which way is right depends on how you are working, not on who is answering.

- `kitty` -- `h-agent-usage-continue-targets-kitty-fz`, built on
  `agent-session-live-fz`: every agent session showing in a kitty window,
  Claude Code, Codex and Antigravity alike, each row with its agent's glyph
  and a preview of the session's title, when it last moved and its last
  prompt. Multi-select, so several tabs resume at once. One synthetic row,
  `frontmost`, sits above the sessions.
- `tmux` -- `h-agent-usage-continue-targets-tmux-fz`: the panes running an
  agent right now, one row each, from `h-agent-session-tmux-panes`, which
  walks every live agent pid up its parents to the pane holding it over one
  `ps` and one `tmux list-panes -a`. The pane *id* is what gets recorded, not
  the session name, because the autoname hooks rename sessions on every
  prompt and a pane does not get renamed. Rows are filtered to
  `agent_session_agents` when the caller sets it, and, when the caller sets
  `agent_usage_continue_profile`, to panes whose Claude config home matches
  that profile: a Claude reset frees one profile's sessions, so the other
  profile's panes would only be noise. Also multi-select.
- `paseo` -- `h-agent-usage-continue-targets-paseo-fz`: the Paseo agents
  alone, in the same picker layout, from `h-paseo-agent-pairs`. Each row's
  preview is the native session's transcript. Multi-select.
- `frontmost` -- no picker; the single target is `frontmost`.

The kitty and tmux pickers offer the Paseo agents as well, as `🧭` rows, and
drop the native session each agent runs: that session is a headless process
under the Paseo daemon, which the live listing reports as an ordinary session
with a tmux session name of its own, although no window or pane holds it. Each
agent therefore appears once, as its Paseo row. `agent_usage_continue_paseo_p=n`
turns this off. The tmux picker's profile filter applies to a Paseo row by the
config home of its native transcript, so a Claude seat's resume offers only
that seat's Paseo agents, and no Codex ones. `docs/paseo.md` ("Native
sessions") covers where the link between agent and native session comes from.

Both pickers share one row-to-target mapper: a Codex row becomes
`codex:<thread-id>` whichever picker it came from, since queueing beats
typing; anything else becomes `kitty:<id>` or `tmux:<pane>` according to the
picker. Antigravity has a reset source but no queue command, so an agy row
becomes a window or pane target and is typed into like a Claude one; the
pickers `agy-status` runs are narrowed to Antigravity sessions, for the same
reason Claude's tmux picker is narrowed to a profile.

## The idle gate, and failing safe

Whether you are at the keyboard matters only for targets that could go
wrong because of it, so the check is decided per target, by its kind. Each
kind has a setting, `agent_usage_continue_idle_min_s_<kind>`: the seconds
the keyboard and mouse must have been untouched before a resume may go to a
target of that kind, where 0 means no idle check. The kinds are `kitty`,
`tmux`, `codex`, `paseo`, `claude_bg` and `frontmost`.

- `kitty`, `tmux`, `codex`, `paseo` and `claude_bg` default to 0. Each
  addresses one exact window, pane, thread or agent and needs no focus, lit
  display or unlocked screen, so it is reliable whether or not you are at the
  machine.
- `frontmost` has no setting of its own by default and uses
  `agent_usage_continue_idle_min_s` (600). It types blind into whatever has
  the focus, which is only safe when nobody is using the machine. It also
  never types on a locked screen, whatever its setting, because synthetic
  keystrokes there go into the password field.
- Any other kind uses `agent_usage_continue_idle_min_s` too.

For example, `agent_usage_continue_idle_min_s_tmux=600 cct` makes tmux panes
wait for ten idle minutes for that one arm; the settings travel into the
armed job, so a value scoped to one call is the one used when it fires.

A target that may not be resumed yet is held back: the notification names
it and the reason (`not resuming frontmost (you were at the keyboard ...)`),
and the other targets are resumed regardless. Failing safe still holds: an
idle time that cannot be read, or a setting that is not a whole number,
holds back the targets that need it. The idle time is read once per fire,
and not at all when every target's setting is 0, so a Hammerspoon that is
down does not stop a tmux or Paseo resume.

The idle time is `hs.host.idleTime()` through `h-hammerspoon-eval`, and what
gets checked is the returned string rather than the exit status, because
Hammerspoon exits 0 whether or not the Lua found anything; a non-number means
"cannot tell", and the job declines on that.

## Knobs

All are `typeset -g` in `agent-usage.zsh`, which is the one place their
defaults live.

- `agent_usage_arm_action` -- `notif` or `continue`.
- `agent_usage_continue_via` -- `kitty`, `tmux`, `paseo`, `frontmost` or
  `fn`; which picker runs at arm time and, for `frontmost`, that none does. `fn` calls the
  function named in `agent_usage_continue_targets_fn` instead of a picker,
  for a caller that chooses by rule; like a picker it runs only once arming
  is certain, which is how `/auto-continue` learns that the limit is really
  blocking (`docs/agent-auto-continue.md`).
- `agent_usage_continue_paseo_p` -- whether the kitty and tmux pickers also
  offer Paseo agents (default `y`).
- `agent_usage_arm_poll_s` -- how often the waiting job re-reads the clock.
- `agent_usage_arm_grace_s` -- how long after the reset a notification
  fires.
- `agent_usage_continue_grace_s` -- the same for a resume; keep it the longer
  of the two.
- `agent_usage_continue_idle_min_s_<kind>` -- per target kind, how long the
  keyboard must have been untouched before a resume may go there; 0 means
  no check. See the idle gate above.
- `agent_usage_continue_idle_min_s` -- the same for `frontmost` and any kind
  without its own setting.
- `agent_usage_continue_text` -- what gets typed; the newline that submits it
  is added per mechanism.
- `agent_usage_arm_targets` -- preset targets, skipping the picker.
- `agent_usage_arm_log` -- where fires are logged.
- `agent_usage_reset_wait_poll_s`, `_drop_pts`, `_fail_warn_n`, `_retry_s`
  and `_note` -- the measured wait's own; see "Waiting for a measured reset".

## The log

Every fire appends one line to `agent_usage_arm_log`: which session fired,
which targets it tried, whether it typed or declined, and why. The dead tmux
pane a fired job leaves behind says the same thing, but only until the next
reboot, and a job that types into your sessions while you are away should stay
answerable for it afterwards.

## Cancel and status

`h-agent-usage-armed-cancel <session…>` kills the named jobs, reaping the
already-fired ones too, since clearing those out is what someone running a
cancel actually wants. `h-agent-usage-armed-status <session…>` prints, per
session, whether it is armed, for when and how long from now, and the pending
action and targets, for example `[action: continue -> tmux:%3 codex:0199…]`.
The action is shown because arming a resume replaces a plain notifier in the
same session and the reverse, and a downgrade should be visible rather than
silent.

Each agent wraps these with its own session list --
`claude-code-usage-armed-cancel` / `-status`, `codex-status-armed-cancel` /
`-status`, `agy-status-armed-cancel` / `-status`,
`agent-usage-reset-wait-armed-cancel` / `-status` -- and
`agent-usage-armed-sessions` prints every session any of them can live in,
Claude's, Codex's, Antigravity's and the manual one, so a single call over
that list sees them all.

## Naming the time yourself

`agent-usage-auto-continue-at <when>` arms a resume for a time you give in natural
language -- `2h`, `tomorrow 9am`, `in 45 minutes` -- parsed by `datenat-unix`.
A phrase that resolves to the past is refused, but by the arm rather than the
parser: `h-agent-usage-arm` rejects any deadline that has already gone,
whoever computed it. The parser's own future-only mode is deliberately not
used, because it rounds down to midnight before it checks and so would refuse
`in 45 minutes` on any day that still has one. No grace is added, because you
named the time rather than an endpoint predicting it. The pickers are the
shared ones with no agent or profile filter, so every live session is
offered, an Antigravity pane included. It is the fallback for every agent,
not only for those without a status command: when an endpoint's reset time
is wrong, or you know something it does not, this is how to override it. It
lives in its own session,
`agent-usage-auto-continue-at`, so it coexists with the Claude and Codex jobs
instead of replacing one, and shows up in their status through
`agent-usage-armed-sessions`.

`agent-usage-auto-continue-at-tmux-fz`, `agent-usage-auto-continue-at-kitty-fz`,
`agent-usage-auto-continue-at-paseo-fz` and `agent-usage-auto-continue-at-frontmost` are
presets over `agent_usage_continue_via`, with `acat`, `acak`, `acap` and
`acafront` as their short aliases.

## All three reports at once

`agent-status` (alias `agst`) displays each selected provider under a compact
heading and rule, in one of two styles (`agent_status_style`, or `--radial` and
`--bars` for one call):

- **radial**, the default: a dial per account, as on the agent-status web panel.
  The outer ring is the weekly window, the inner one the 5h window, the figure
  the fuller of the two, and a tick on each ring marks how much of that window
  has passed: an arc past its tick is spending faster than the window allows.
  Under each dial: the account, then the fullest window and when it resets.
  A golden dot on a dial's corner is an unused reset (Codex's "Full reset"
  grants), the figure in it the full days until it expires, up to four.
  Logins of one workspace are named by handle, the workspace once beneath. In
  kitty or Ghostty the rings are images (kitty's graphics protocol, through
  Unicode placeholders); inside tmux that needs `set -g allow-passthrough on`.
  Elsewhere, or with `agent_status_graphics=no`, they are drawn in Braille. Each
  provider's section is only as wide as its dials, so sections sit side by side
  in rows as wide as the terminal, with one blank line between rows and none at
  the end. When that would not leave a line for the next prompt (`$LINES`, or
  `agent_status_rows`), the blank lines go too. This style needs the
  agent-quotas daemon; the fan-out below draws bars.
- **bars**: account headers align name, status, plan, provenance and email;
  quota rows share the same short windows, usage bars and two-unit relative
  resets as `agy-status`, each bar ticked (`│`) at how much of its window has
  passed. Long labels are clipped to fit the terminal. At 80 columns the rows
  use relative times; wider terminals add dim local reset timestamps.
  `agent_status_absolute_p=n` hides the optional timestamps.

`agent_status_columns=80` fixes the width.

The default providers are Claude Code, Codex, Antigravity and OpenCode, whose
seats are Alibaba's Token Plan and OpenRouter: each seat OpenCode is signed in
to on this machine. To choose others, or their order:

```zsh
agent_status_agents=(claude codex)
agent-status
agent-status claude codex          # the same, for one call
```

The fan-out (no daemon) has no OpenCode reader, so it leaves `opencode` out of
the default list.

The array, or the arguments, also set section order.

When the agent-quotas daemon answers, `agent-status` is a single call to
`agent-quotas agent-status`, which renders the same report and JSON from its
cache: no fan-out, no garden. Colour and width are still decided by the zsh
function, and the report still goes through `pager-if-overflow-streaming`. A
provider name it does not know, `agent_quotas_p=n`, or a host without the daemon
takes the fan-out described below.

`agent-status --json [AGENT...]` prints the same accounts as one JSON document
instead, for programs: `{generated_at, providers: [{agent, title, error,
accounts}]}`. Each account has `name`, `state`, `tier`, `source`, `email`,
`error`, `login`, `windows` (`family`, `window`, `used_percent`, `resets_at` in
Unix seconds or null) in display order, and `notes` (`severity`: `alarm`,
`warning` or `info`; `text`). The terminal layout is drawn from this same
model (`account_model` in `python/agy_status_render.py`), so the two cannot
disagree. A private phone panel reads this document through BrishGarden's
client (`brishzgo -- agent-status --json claude codex agy`), so renaming or
dropping a field breaks it; adding one does not. Collection runs concurrently through
`parallelm --keep-order` in BrishGarden. Workers return compact JSON envelopes;
the local renderer formats each section as it arrives and sends it through
`pager-if-overflow-streaming`. Fetching and machine-readable provider commands
retain their existing behavior and JSON contracts. Their credential-source
paths and repeated report titles do not appear in the combined human view.

Colour is resolved at the caller's terminal before the pipeline, so garden
workers and the pager cannot accidentally disable it. `agent_status_color`
accepts `auto`, `always` and `never`; a pipe or any set `NO_COLOR` disables
styling. Green means below 70% used, yellow means 70 through 89%, and red means
90% or more. Error rows remain inside the relevant account/provider, without
hiding other sections. Missing usage is shown as unavailable, never as 0%.

Claude cache age, stale warnings and extra-usage information remain visible,
and a cloud-session credit is noted while money is left on it (see
`docs/claude_code_usage.md`).
Codex reset credits, credit balances, reserve capacity, applicable model limits,
blocked reasons and multi-account summaries remain visible too. Reserve rows
include the model needed to use that allowance. For example (illustrative
values, email masked):

```text
Claude Code  ───────────────────────────────────────────────────────────────────

default  ready  max   cache 2m
  Claude      5h      █████░░░░░    52%  resets in 1h 25m
  Claude      weekly  ████████░░    83%  resets in 4d 7h

work     ready  team  cache 2m
  Claude      5h      ████░░░░░░    35%  resets in 2h

Codex  ─────────────────────────────────────────────────────────────────────────

auth  ready  pro  live  masked@example.test
  Codex       weekly  ██████░░░░    61%  resets in 2d 11h
  Reset credits: 1 available (Full reset, expires in 4d)
```

After editing shell collectors, ask the owner to run `brishz-restart` before
using them through the garden. Python renderer-only changes load on the next
report without restarting the garden.

`agent-usage-armed-cancel-fz` is the middle ground between the two bulk
commands, for when several agents have jobs armed and only one or two of
them should go -- `agent-usage-armed-status` prints every job but cancels
nothing, and `agent-usage-armed-cancel` with no arguments takes them all.
It walks the same `agent-usage-armed-sessions` list and opens an fzf picker
with one row per session that still exists, armed ones first and soonest
at the top, each showing the session name, when it fires (RFC-3339) and how
long from now, plus the pending action and targets, with sessions whose job
has already fired listed last as `fired` alongside the same action and
targets so they can be reaped from the picker too. It is multi-select, and
enter cancels everything selected through `h-agent-usage-armed-cancel`;
if nothing is armed it says so and does nothing, and selecting nothing
cancels nothing.

## Waiting for a measured reset

`agent-usage-reset-wait [options] <codex|claude>` waits for a reset it can
measure, not for a time the provider announced. Codex has reset limits early,
at times its report did not predict, and a deadline job sleeps through those.
This one reads the provider's usage every `--poll` (default 5 minutes) and
fires once a watched window has visibly come back:

- With `--below PCT`, once every watched window reads below PCT% used.
  Without `--gauge`, the watched windows are those at or above PCT when it is
  armed; if there are none, the condition already holds and nothing is armed.
- Without `--below`, at the first measured reset of any watched window (all of
  them, unless `--gauge` narrows it): a fall of more than
  `agent_usage_reset_wait_drop_pts` points (20) between two readings, or the
  reset time moving more than a minute later while the window was in use. An
  unused window pushes its reset time on without resetting, hence the in-use
  test. A reported reset time alone never counts.

Windows are named `<account>.<window>`: the Codex auth alias or the Claude
profile, then `5h`, `7d` or `model7d` (Claude's model-scoped weekly window).
The readers are `h-codex-status-gauges` (`codex-status --json`, its
`.quota.windows`) and `h-claude-code-usage-gauges` (`claude-code-usage-all
--json --no-relogin`, skipping any profile with an error or a stale cache).
Claude's five-hour window rolls over several times a day, so name the window
there, e.g. `--gauge 'work.7d'`.

When it fires it sends `QUOTA RESET (measured by agent-usage-reset-wait):
<provider> <window> <before>% -> <now>%. <note>` to each `--to` target,
through the delivery described above, idle gate included; with no target it
only notifies. Three things differ from the deadline job:

- A target it cannot reach, typically a Paseo agent that is busy at that
  moment, is retried every poll for `agent_usage_reset_wait_retry_s` (2 hours).
- After `agent_usage_reset_wait_fail_warn_n` (6) failed reads in a row, the
  targets are told once that headroom is unknown, and the wait goes on.
- `--max-wait DUR` ends it early, and the targets are told that no reset came.

`--to self` names the calling Paseo agent (`PASEO_AGENT_ID`), and `--pick`
adds targets from the `agent_usage_continue_via` picker. An agent outside
Paseo runs it with `--fg` as a background task its own harness tracks: the
command exits 0 at the reset and 124 at `--max-wait`, and that exit is what
wakes the agent. A coordinator in Paseo waiting for Codex to come back below
60% would arm:

```zsh
agent-usage-reset-wait --below 60 --to paseo:<agent-uuid> --name coord \
    --note 'Re-read usage, then resume the paused work.' codex
```

`--dry-run` sends nothing and may poll faster than the usual 30-second floor,
so it is the way to try the reader and the condition:

```zsh
agent-usage-reset-wait --fg --dry-run --below 1 --poll 5 --max-wait 20 codex
```

Detached, the wait lives in the tmux session `agent-usage-reset-wait-<name>`
(`<name>` defaults to the provider), started from `$HOME` because it outlives
the directory that armed it. Arming the same name again replaces it. The
condition and the latest reading are recorded on the session, so
`agent-usage-armed-status` and `agent-usage-reset-wait-armed-status [name]`
show what it is waiting for, and `agent-usage-reset-wait-armed-cancel [name]`
stops it. Arms and fires go to `agent_usage_arm_log`; the pane shows every
reading.

## The caveat

The deadline job trusts the reset timestamp it was armed with, plus the grace,
and does not re-check usage when it fires. If the endpoint lags behind its own
reset time, or the limit is hit again in the meantime, the resume is spent on
a session that is still blocked, and nothing remains armed afterwards. The
notification and the log line still go out, so you can tell that it happened.
The measured wait above does not have this problem, since it fires on a
reading rather than a clock.
