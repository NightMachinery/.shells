# Auto-continue for Paseo

The shared `/auto-continue` skill recognizes a Paseo agent and registers it
instead of a terminal: `PASEO_AGENT_ID`, or in an OpenCode agent's shell,
which has none, what `agent-desk whoami --paseo-id` prints (agent-desk maps
`OPENCODE_SESSION_ID` to the agent through Paseo's records; nothing here
repeats that lookup). It supports Claude (Default), Claude
(Work), and Codex providers, including aliases with their own `CODEX_HOME`.
Enable it explicitly or set `paseo.default_auto_continue` in agent-quotas to
enable recently active main agents with no prior decision. The default option
ships disabled. An explicit `off` opts the agent out.

Inside a Paseo agent, use `/auto-continue`, `/auto-continue status`, and
`/auto-continue off`. The underlying functions are
[agfi:agent-auto-continue-on], [agfi:agent-auto-continue-status], and
[agfi:agent-auto-continue-off].

From a shell on the daemon's computer, pass the exact Paseo agent UUID:

```zsh
paseo-auto-continue-on AGENT_UUID
paseo-auto-continue-status AGENT_UUID
paseo-auto-continue-off AGENT_UUID
```

These are [agfi:paseo-auto-continue-on],
[agfi:paseo-auto-continue-status], and [agfi:paseo-auto-continue-off].
`--home PATH` selects a local daemon home; `--poll SECONDS` changes the
five-minute default (minimum 30 seconds). Run the watcher on the daemon host,
where its agent state and provider credentials are available. Remote
`PASEO_HOST` connections are rejected. `--frontmost` is unsupported for Paseo.

To pick agents instead of passing UUIDs, use `agent-auto-continue-fz` and
`agent-auto-continue-off-fz` (see `docs/agent-auto-continue.md`, "From another
shell"). They list Paseo agents next to ordinary sessions, each agent once.

### Compared with `ccp` and `paseo-continue-fz`

`paseo-continue-fz` (`agent-continue-paseo-fz`) resumes now: it offers the
agents this watcher's own test finds stopped at a usage limit and whose
seat has quota left now (`paseo-auto-continue-stopped --usable`; `-a` for every
root agent) and sends `Continue.` at once, arming nothing.

`ccp` (`claude-code-usage-auto-continue-paseo-fz`, see
`docs/agent-usage-armed.md`) is the other way to resume Paseo agents later. It arms
a one-shot job for the current Claude profile's reset and sends `Continue.`
to the agents picked at arm time. Its picker offers the agents this watcher's
own test finds stopped at a usage limit, registered or not and subagents
included (`paseo-auto-continue-stopped` lists them; `-a` offers every root
agent). Once picked, it sends even if an agent never hit the
limit, as long as the agent is idle with no pending permission when the job
fires (a Paseo target has no keyboard idle check unless
`agent_usage_continue_idle_min_s_paseo` sets one). The watcher here is
failure-driven instead: it waits for that agent's own quota-failed turn and
checks that agent's own provider quota. Do not arm both for one agent, or it
can be sent `Continue.` twice.

## When it resumes

A private registration binds the exact agent ID, daemon home, provider
configuration and native profile directory. Labels may change without
invalidating it; provider launch settings or profile changes disable it and
require explicit re-registration.

The worker watches that agent's persisted error state. It only checks account
usage after that agent's own failed turn contains a quota/rate-limit error.
An agent with no quota-failed turn, a running agent, a permission request,
an unrelated network error,
or another session exhausting the account does not trigger a continuation.

Where the failed turn is recorded depends on the provider. An error status
with the limit in `lastError` covers Antigravity and most others. Claude and
Codex end a limit stop as an ordinary finished turn instead, so Paseo shows the
agent idle with no error, and the stop is read from the provider's own log:
Claude's session transcript (a last `isApiErrorMessage` entry with
`error: "rate_limit"`), and Codex's rollout under `CODEX_HOME/sessions`, found
by the day encoded in its UUIDv7 thread id (the last root `task_complete`
carrying a usage-limit error). Either counts only while it is still the last
turn. The watcher and `paseo-auto-continue-stopped` share these tests.
`--usable` checks each stopped agent's own quota: Claude and Codex through
their usage readers, Antigravity through `agy-status --json` in its cache-only
mode (the agent's account is `AGY_ACCOUNT_ID` from its provider, else `m`, and
every pool that limits its model counts, by `agy-best`'s rule). An agent whose
quota is unknown (a stale agy cache, or a provider such as copilot whose usage
is not read here) is kept with a note on stderr rather than hidden.

Quota comes from the existing `claude_code_usage.py` or `codex_status.py`
reader, with the selected provider's profile directory. Claude checks its
session, account-wide weekly and applicable model-family weekly windows.
Codex uses the active account's existing `.quota.blocked` verdict, not the
quota of whichever other account has room. Claude authentication refresh via
print-mode `/usage` is disabled; a credential/read error simply postpones the
check. Targeted profile token files work as in `claude-code-usage`.

Once usage is possible again, the worker checks that the same failed turn is
still current and no permission request or user continuation appeared. It
then records that turn as claimed and calls:

```sh
paseo send AGENT_UUID 'Continue.' --home DAEMON_HOME --no-wait --json
```

The message is plain `Continue.`. The agent can keep its registration after
finishing work because a completed turn does not trigger a resume. One failed
turn gets at most one automatic send, including across watcher restarts. If a send
fails or times out, its outcome may be uncertain, so the watcher disables
itself rather than sending again. Inspect the agent before explicitly arming
it again. Repeating `on` for an already enabled registration preserves the
claimed turn.

Delivery uses Paseo directly, so it needs no keyboard focus, idle-time gate,
unlocked display or attached TUI. Manual messages sent between the final
check and the CLI send can still race the watcher; the CLI has no conditional
send operation. Turn it off before intentionally abandoning a blocked task.

## Worker and state

Where the [agent-quotas](https://github.com/NightMachinery/agent-quotas) daemon
answers, `paseo-auto-continue-on|off|status|stopped` and the pickers' listing
call `agent-quotas continue ...` (`list` becomes `continue list --paseo`) with
the same arguments, and the daemon's Paseo engine does the checking: no tmux
worker is started, and `status` reports `watcher: agent-quotas daemon`. It
reads and writes these same registration files under the same lock, so claims
carry over in both directions. A call that does not name a Paseo agent by its
full UUID (argument or `PASEO_AGENT_ID`), `agent_quotas_p=n`, or a host without
the daemon uses the script and its worker as described below. Workers started
before the switch keep running until they are stopped; both take the lock and
record the claim before sending, so a failed turn is still resumed at most once.
The agent-quotas engine skips keeper pings that failed on quota. The legacy
Python worker lacks this filter.

Each registration has a detached tmux worker named
`paseo-auto-continue-<hash>`, which outlives the originating shell. State lives
under `${XDG_STATE_HOME:-~/.local/state}/agent-sessions/auto-continue-paseo/`
in private files. `status` reports the worker name so its output can be
inspected with `tmux attach` or `tmux capture-pane`.

`off` disables the registration under the same lock used for sends before it
returns. The idle worker exits at its next check; it is not killed. A reboot
stops workers, and another `on` starts the worker again. No daemon restart is
needed.

### Collected idle runtimes

Paseo can unload an agent runtime after an hour of inactivity and report the
stored agent as `closed`. The watcher recognizes its persisted quota error
or the last quota-failed turn in the Claude/Codex transcript, just as it does
for a loaded runtime. Quota recovery can therefore resume the agent without
opening it in Paseo first. An archived agent or a later conversation turn
still prevents continuation, and an already claimed failure is not sent again.

To diagnose this, compare `Collected idle agent runtime` and
`Agent resumed from persistence` in the daemon log with the worker's
scrollback and the provider transcript. Workers started before this fix
must be restarted to load the new Python code; preserve their registration
files so claimed failures remain claimed.

The watcher supports local Claude default/work subscription profiles and
Codex account quota. It does not automatically choose another provider or
account, and it cannot recover an error that Paseo fails to persist as a
quota-failed turn. Credentials are read at check time from the bound profile;
turn the watcher off before signing that profile into a different account.

Code: `python/paseo_auto_continue.py` (the fallback),
`zshlang/auto-load/others/paseo-auto-continue.zsh`, the shared dispatch in
`zshlang/auto-load/others/agent-auto-continue.zsh`, and agent-quotas's Paseo
engine (a port of the script).
