# Move a terminal session to Paseo

Install or update the CLI with [agfi:paseo-install]:

```zsh
paseo-install
paseo-install 0.10.2                 # optionally choose a version
npm-install @getpaseo/cli            # uses pnpm when available
paseo-cli-update                     # same as paseo-install
```

Neither function touches the daemon. A running daemon keeps its old version
until `paseo daemon restart`; start a stopped one with `paseo daemon start`.

The installer uses [agfi:npm-install], which selects pnpm when available and
npm otherwise. It allows the native dependency builds for `esbuild`,
`msgpackr-extract`, and `node-pty`. See
[global npm installation issues](npm-global-installs.md).

When migrating an active standalone daemon from npm to pnpm, install its current
version first and put `PNPM_HOME` on `PATH`, using pnpm's own shim directly.
Do not symlink that shim into another directory: its paths are relative to its
location. Keep the old npm
package until the daemon has been restarted from pnpm in a planned maintenance
window. Installing or replacing the CLI alone does not move a running daemon.

To install the desktop app alongside the package-manager CLI:

```sh
brew install --cask --no-binaries paseo
```

The cask normally links its bundled CLI as `paseo`, conflicting with the
existing binary. `--no-binaries` installs `/Applications/Paseo.app` without
replacing that link. The desktop's bundled CLI remains available at
`/Applications/Paseo.app/Contents/Resources/bin/paseo`.

## Run the daemon independently of Desktop

Use a standalone package-manager CLI when the daemon should outlive the Desktop
app. Installing the CLI does not transfer ownership of an already running daemon.
Desktop's built-in daemon management must also be disabled, or opening the app
can start its bundled daemon again.

Before switching, compare `paseo --version` with
`paseo daemon status --home "$HOME/.paseo" --json`. Install a matching CLI
version first. Plan the handover when active agents can be interrupted: stopping
the supervisor ends its worker and can interrupt provider processes and terminals.

At the handover:

1. Disable built-in daemon management in Desktop's settings, then quit Desktop.
   Verify the old supervisor has exited with the CLI's `daemon status` command.
   If it remains running, stop that home explicitly:

   ```zsh
   paseo daemon stop --home "$HOME/.paseo"
   ```

2. Start the standalone daemon from the same home:

   ```zsh
   paseo daemon start --home "$HOME/.paseo"
   paseo daemon status --home "$HOME/.paseo" --json
   ```

3. Confirm `desktopManaged` is false and the supervisor comes from the
   standalone installation. Reopen Desktop as a client and verify the same
   supervisor remains running. Keep the existing home to retain stored agents,
   workspaces, configuration, and daemon identity.

`launchers/various-darwin.zsh` calls `paseo daemon start` when the CLI is
installed, so the next launcher run starts it using the saved configuration.
The launcher skips this step when Paseo is absent. An already running daemon
is left in place; this startup hook does not transfer Desktop ownership.

`start` launches a background supervisor that survives the invoking shell.
It does not install a login service. `daemon restart` only replaces the worker
inside the existing supervisor, retaining its launch and binary; use stop/start
to change ownership or the supervisor installation.

On macOS, Desktop persists the setting as
`settings.daemon.manageBuiltInDaemon` in
`~/Library/Application Support/Paseo/desktop-settings.json`. Prefer the app's
settings control: Desktop caches the file, and its legacy-settings migration
can otherwise overwrite a manual edit.

Start and restart the daemon with `paseo-start` and `paseo-restart`. Agents
inherit the daemon's environment, and the personal Claude provider sets no
`CLAUDE_CONFIG_DIR`, so a daemon started from inside a work-profile session ran
every personal agent on the work account (2026-11-03). Both functions drop all
`CLAUDE*` and `PASEO_AGENT*` variables first. `paseo-restart` stops the
supervisor too, since `daemon restart` keeps its environment; it ends every
agent turn, including the caller's, so run it detached from an agent.

Both run the `paseo` that `h-paseo-bin` prints, which is the linked fork build
when there is one (next section), rather than the first `paseo` on PATH. The
order of PATH depends on how the shell was started: in a shell under launchd,
pnpm's directory comes before `~/bin`, so an older npm CLI would start, and a
CLI refuses a `config.json` with a key it does not know. Use `h-paseo-bin` in
any script that a launchd job may run.
`zshlang/tests/paseo-daemon-start.zsh` covers this.

See the official [daemon lifecycle reference](https://paseo.sh/docs/cli.md#daemon-management).

### A daemon built from a fork

A machine with a private `~/.ypaseo` (the YPaseo fork's tooling) can run a
daemon built from the fork instead of the npm release. `build-daemon.zsh` there
stages a release under `~/.local/share/ypaseo-daemon`, and `paseo-start`
switches to it with a `paseo` link in `~/bin` or `~/.local/bin`, whichever
comes first on PATH (the Macs differ). It does that only while no daemon runs,
because the daemon loads its code when it starts, and the CLI must match the
daemon it talks to. A staged build therefore waits for the next restart.
`~/.ypaseo/daemon-activate.zsh --off`, run while the daemon is stopped, goes
back to the npm CLI; `paseo-cli-update` warns while the link shadows it.

Our two changes to Paseo used to be patches applied to the installed app and
daemon at login and after each update: no "Set up worktree scripts" callout,
and no phone push when a scheduled run merely finishes. Both are YPaseo changes
now, recorded in the fork's `YPASEO.md`, so the official app and the npm CLI
run unpatched.

## Tailnet HTTPS on port 6767

Keep the daemon listening on `127.0.0.1:6767` and use Tailscale Serve to
provide HTTPS on tailnet port `6767`. Serve manages the certificate and forwards
HTTP and WebSocket traffic to the local daemon. This keeps local CLI connections
working without restarting Paseo or managing certificate files yourself.

Inspect the existing routes first, then add the proxy:

```zsh
tailscale serve status
tailscale serve --bg --https=6767 http://127.0.0.1:6767
```

If an existing route serves a file or Unix socket, Tailscale may require root
even when updating another port. Use `sudo -kA tailscale serve ...` with the
configured askpass helper. For a password entered in an attached tmux terminal,
use `command sudo -k tailscale serve ...` so sudo reads from that terminal.

Ensure the machine's full Tailscale DNS name is allowed by `daemon.hostnames`
in `~/.paseo/config.json`, preserving the existing entries. In Paseo's direct
connection settings, enter that DNS name, port `6767`, enable **Use SSL**, and
supply the daemon password if configured.

Verify from another tailnet device, using the machine's actual DNS name:

```zsh
curl --fail https://HOST.TAILNET.ts.net:6767/api/health
```

A successful response reports `status: ok`; leave certificate validation enabled.
When migrating an existing HTTPS route from port `8443`, verify `6767` first,
update the saved client connections, then remove only the old route:

```zsh
tailscale serve --https=8443 off
tailscale serve status
```

Keep unrelated routes, such as port `443`. `--bg` persists the proxy across
Tailscale restarts; the Paseo daemon must also be running. See
[Tailscale Serve](https://tailscale.com/docs/reference/tailscale-cli/serve) and
[Paseo connectivity](https://paseo.sh/docs/connectivity.md).

## Back up schedules

The daemon keeps each schedule and heartbeat as one file in
`~/.paseo/schedules/`, with its definition and its whole run history. Nothing
else backs them up. [agfi:paseo-schedules-export] writes the definitions only,
by default to `configs/paseo-config/schedules/<host>/` in the private notes repository:
`<id>.json` (name, status, cadence, target, dates) and `<id>.prompt.md` (the
prompt, so an edit shows as a readable diff). Run history and next and last run
times are left out, because they change on every run. A schedule deleted in
Paseo loses its files there, and git history keeps the old version.

The daily notes commit schedule runs the export on each Mac before committing,
so every prompt change is versioned within a day. To restore a schedule,
recreate it from those two files with `paseo schedule create`.

## Official agent skills

The upstream [`paseo` skill](https://github.com/getpaseo/paseo/tree/main/skills/paseo)
and its `paseo-help` companion are installed under
`~/code/skills/paseo/skills/`. [agfi:agent-skills-link] exposes these sources to
Codex, the installed Claude profiles, and Antigravity without copying them.
Use `paseo` for agent/workspace operations and `paseo-help` for product questions
and troubleshooting. These are upstream skills, separate from [agfi:2paseo].

## Terminal handoff

Run this from Claude Code's shell shortcut, or a shell inside Codex:

```zsh
! 2paseo
```

[agfi:2paseo] resolves the current native conversation's exact UUID,
transcript, working directory, and profile. It starts an independent tmux
worker, then returns so the shell operation can finish. The worker prepares
the local Paseo daemon and provider before gracefully stopping the source
process. It imports that same conversation ID and runs `paseo attach` in its
tmux session. Within tmux, the command switches to that session. Elsewhere it
prints the `tmux attach-session` command; the worker still performs the handoff.

The UUID keeps the case it was created in. Claude Code names a transcript after
the session ID it was given, so a session started with macOS `uuidgen` has an
uppercase one, and Paseo opens `<id>.jsonl` exactly as spelled. A mixed-case
ID is refused.

This resumes saved history in a new provider process. It does not adopt the
original process. Source history is retained. Right after the import, the
worker sets the source's model and effort and sends the agent one fixed
briefing, so it resumes on its own (see [Follow-up after import](#follow-up-after-import)).

`paseo attach` streams output and does not provide an interactive coding-agent
prompt. Use the Paseo desktop/mobile client, or another shell for commands such
as `paseo send <agent-id> "continue"` and `paseo permit ls`. Ctrl+C detaches the
output observer. The bundle's `status/result.json` contains the imported Paseo
agent ID, and `status/followup.json` what the post-import follow-up did.
Re-running `python3 "$NIGHTDIR/python/paseo_handoff.py" run
<bundle>/plan.json` attaches that saved result without importing again. If
`status/import-request.json` exists without a result, inspect Paseo before
retrying: the import's outcome is unknown, so automatic replay is refused.
If already inside a Paseo agent, `2paseo` opens an observer for that agent
without importing or stopping it.

## Follow-up after import

`prepare` reads the model and effort the source session last used from its
transcript, and stores them in the plan as `model` and `effort`:

- Claude: the model comes from the latest `model` attachment
  (`attachment.identity.modelId`), which keeps a context suffix such as
  `[1m]`. Only a transcript without such an attachment falls back to the
  latest reply's `message.model`, which drops that suffix. The effort is the
  latest reply's top-level `effort`. Synthetic replies are skipped, and a real
  reply without an effort (Haiku's) means none applies.
- Codex: the latest `turn_context` record's `payload.model` and
  `payload.effort`.

A value that is missing, or does not look like a model id or a known effort
level, becomes null with a warning. It never blocks the handoff.

After a successful import and before attaching, the worker runs three steps:

1. When the model is known, it sets it with `python/paseo_set_model.mjs`. The
   CLI has no model flag, so this helper loads the installed `@getpaseo/cli`
   package, found through the `paseo` executable or its pnpm shim at run time
   rather than a fixed version path. It connects the way
   `paseo agent update --home` does and calls the daemon client's
   `setAgentModel`. The daemon stores a model without checking it, and a wrong
   one can break the conversation, which is why only the source's own model
   is ever sent.
2. When the effort is known, it runs
   `paseo agent update <id> --thinking <effort> --home <home>`. The model goes
   first because Paseo checks an effort against the agent's current model.
   `auto` is skipped: no provider accepts it, and it means the default.
3. It always sends one fixed briefing with
   `paseo send --no-wait --prompt-file`. The briefing tells the agent that it
   now runs in Paseo and that the original process was stopped, and asks it to
   repair what the move broke before continuing: scheduled tasks and cron jobs
   (recreated as Paseo schedules or heartbeats), in-process subagents and
   background shells, stopped workflows, monitors, holds and screen banners.
   It then asks the agent to confirm its model and effort with the
   `paseo-model-update` skill, and says which of the first two steps
   succeeded. After a move to another account (`--to`, below), it also says
   so, and with `--skip-subagents` that the subagent transcripts were not
   imported and where they remain. The text is kept in
   `status/followup-prompt.txt`.

Each step is best effort. A failure is recorded and the next step still runs;
none of them fails or rolls back the handoff. `status/followup.json` records
each step's value and outcome: `ok`, `failed` with a generic reason (CLI output
stays withheld), or `skipped`. A re-run that finds a saved result but no
`followup.json` does the follow-up once before attaching. Once `followup.json`
exists, a re-run only attaches. A bundle prepared before this follow-up existed
has no `model` key in its plan and is never briefed, so re-attaching to an old
agent sends it nothing.

To check that the helper can reach the local daemon without changing anything:

```sh
node python/paseo_set_model.mjs --paseo "$(command -v paseo)" --home "$HOME/.paseo" --check
```

## Moving to another account

Each Claude account is a config directory, such as `~/.claude` and
`~/.claude-work`. Without options, `2paseo` imports a session into the account
it came from. `--to` moves it to another one instead, for example to spend a
quota that is about to reset:

```zsh
! 2paseo --to ~/.claude
! 2paseo --to=~/.claude --wait-exit --no-switch
```

The value is an absolute path or a `~/` path (a quoted `~/` is expanded too).
It must be an existing Claude config directory with a `projects/` folder,
other than the session's own and not sharing its `projects/`. Only Claude
sessions can move; `--to` is refused for Codex, and inside a Paseo agent.

The destination is the source's own layout under the target:
`<target>/projects/<project folder>/<id>.jsonl`, plus the session's sidecar
directory `<id>/` beside it (subagent transcripts, tool results, workflow
state). Paseo finds the copy there because it derives the same project folder
name from the same working directory.

`prepare` refuses, before anything is stopped, when either destination path
already exists, or when the target has no usable provider entry. It resolves
the target's provider exactly as it would for a source home. The default
homes (`~/.claude`, `~/.codex`) use the built-in `claude` and `codex` entries.
Any other directory reuses the entry already configured for it, whatever its
name (a hand-made `claude-work` counts), or gets a new one named after its
folder: `~/.claude-work` becomes `claude-work`, with a short hash suffix only
when that name already points elsewhere. Older versions made hash-only
`handoff-<agent>-<hash>` ids, including a duplicate of the built-in Codex. The provider
diagnostic must report the target as the entry's config directory. The worker
repeats both checks before it stops the source, since either can change in
between.

### The copy

The worker copies once the source has exited and the checks that no writer
remains have passed, so the copy is the final transcript, and before it
imports:

- Every file is created exclusively, so nothing is ever overwritten. Files get
  mode 0600 and directories 0700, like the bundle's private files, and files
  keep the source's times.
- The transcript is checked byte for byte against its source by SHA-256.
- Symbolic links and special files in the sidecar are skipped and counted, not
  followed.
- Project memory (`projects/<project folder>/memory/`) belongs to the account
  and is not copied.
- The source transcript and sidecar are never modified or deleted.

With `--skip-subagents`, the copy leaves out `<id>/subagents/`, the subagent
transcripts (see [Large sessions](#large-sessions)); everything else in the
sidecar is copied as usual.

`status/copy.json` records both paths, the transcript's size and SHA-256, and
the sidecar's file, directory, byte and skipped counts. With
`--skip-subagents` it also has `skipSubagents: true` and, under
`sidecar.skippedSubagents`, the path, file count and bytes left out. The import then runs
with the target's provider, and `status/import-request.json` names the copied
transcript.

### What changes for the agent

Model and effort follow as for any handoff. Everything that belongs to the
account does not: memory directories, account-level instructions such as a
profile overlay `CLAUDE.md`, connectors and MCP servers, installed skills,
settings and hooks, and quotas. The briefing tells the agent it moved from
the source config directory to the target, and asks it to re-read its project
instructions and check that the tools and skills it relies on are present.

### When the copy fails

A failed copy removes only what it created, imports nothing, and names both
paths in its error. By then the source has stopped, so resume the original
natively in its own account with the printed recovery command, and run
`2paseo --to` again from there if you still want to move. Its transcript is
exactly as it was.

Ctrl+C in the worker's pane cleans up the same way. Only a worker killed
outright in the middle of a copy (by a signal, or with its tmux session) leaves
its partial destination behind. `2paseo` will not overwrite it: inspect it,
and delete it yourself before retrying.

A re-run of the same plan after a completed copy neither stops nor copies
again. It checks that no writer has appeared and that both transcripts still
match the recorded SHA-256, then imports. An import whose outcome is unknown
(`status/import-request.json` without a result) is never retried, as for any
handoff.

The original transcript always stays where it was. Resuming it natively after
the move works, but forks the conversation: Paseo continues the copy in the
target account.

## Provider logins

When a provider's login on a host expires (Claude: "Failed to authenticate: this login reached
its time limit"), log it in again **through that host's daemon**:

```zsh
paseo-auth-login-claude-m            # this Mac
paseo-auth-login-claude-m other-mac  # another Mac, over SSH
paseo-auth-login-codex-m other-mac
paseo-auth-login <provider-id> [ssh-host]
```

Each runs `paseo provider login <provider>` on the host (a YPaseo fork command): the daemon starts
the provider's own login, prints the sign-in link, and reads the code you paste. The app offers
the same as a **Log in** button on the error.

Why not `claude auth login` over SSH: on macOS the login keychain is locked outside the desktop
session, so a login over SSH lands in `~/.claude/.credentials.json`. The daemon's agents run in
the desktop session, where Claude reads the keychain first, so they keep the expired login while
`claude auth status` over SSH says you are logged in. A terminal opened in the Paseo app on that
host also works, since the daemon's terminals share its session.

## Large sessions

To load a Claude session, Paseo 0.10 reads these files, each whole into memory
as a string, and then parses them:

- the transcript, `<id>.jsonl`;
- every `*.jsonl` and `agent-*.meta.json` at any depth under `<id>/subagents/`,
  which holds the subagent transcripts, including the workflow agents' under
  `subagents/workflows/<run>/`;
- every `*.json` directly in `<id>/workflows/`.

It does this at import, and again whenever it resumes or reloads the agent:
after a daemon restart, a settings change, or reopening an archived agent. A
long session with many workflow runs can hold far more than the daemon's heap
allows. One with a 21 MB transcript and 745 MB of subagent transcripts in 314
files crashed the Paseo 0.10.2 daemon ("Reached heap limit", at about 3 GB)
during `paseo agent import`, which stops every Paseo agent with it. The tool
results under `<id>/tool-results/` are not read.

So `prepare` measures what Paseo would read, for every Claude handoff with or
without `--to`, and refuses before anything is stopped when it exceeds the
limit, 200 MB (decimal megabytes) by default. The refusal states the sizes of
the transcript, the subagent transcripts (with their file count) and the
workflow files, and prints the commands to run instead. The worker measures
again before it stops the source and once more after the source has exited,
because the session can keep growing in between (`--wait-exit` leaves it
running for up to ten minutes). A refusal after the exit imports nothing and
prints the native recovery command, like any failure at that point. A Codex
session is not measured: Paseo's Codex provider reads no sidecar.

```zsh
! 2paseo --to ~/.claude --skip-subagents     # leave the subagent transcripts behind
! 2paseo --max-import-mb 900                 # the daemon has more heap
```

`--max-import-mb <n>` raises the limit. Use it only when you know the daemon
has the heap for it (Node's `--max-old-space-size`).

`--skip-subagents` leaves the subagent transcripts out of the import. Claude
Code resumes the conversation from the main transcript alone; the subagent
transcripts only feed Paseo's history view, which then lacks the subagents'
detail. The briefing tells the agent so, and where the originals are.

`--skip-subagents` works only with `--to`. The copy in the target account
leaves `<id>/subagents/` out, the originals stay where they are, and since
Paseo only ever reads the copy, they stay out of every later reload too.
Within one account Paseo reads `<id>/subagents/` where it lies, so 2paseo
would have to move the user's files to keep them out. A temporary rename for
the duration of the import was considered and rejected: the next reload of the
agent, which can be the model update right after the import, would read them
again and crash the daemon anyway. So 2paseo refuses `--skip-subagents`
without `--to` and says why.

If you cannot move accounts, you can set the folder aside yourself, knowing
that Paseo then never shows those subagents: after the session has exited,
`mv <id>/subagents <id>/subagents.set-aside` in its project folder, and run the
handoff from a fresh `claude --resume`. Renaming it back later makes Paseo
read it again on its next reload.

## Native sessions

A Paseo agent runs a native Claude or Codex session: a headless
`--input-format stream-json` process (or a Codex `app-server`) under the Paseo
daemon. The live session listing reports that process as an ordinary session,
and may even give it a tmux session name, though no window or pane holds it and
only Paseo can talk to it.

The agent's stored record, `${PASEO_HOME:-~/.paseo}/agents/<dir>/<uuid>.json`,
names that session as `.persistence.nativeHandle`, with
`.persistence.metadata.provider` saying `claude` or `codex`. The helpers in
`zshlang/auto-load/others/paseo.zsh` read the records directly rather than
asking the daemon: they give the same agents and statuses as
`paseo ls --global` (checked on Paseo 0.10.2) in about 20ms instead of 900ms,
plus the native handle the CLI does not print. The Python watcher
(`python/paseo_auto_continue.py`) still reads one full record by id on its own,
with the same two-level layout, because it needs fields such as `lastError`.

- [agfi:paseo-ls]: one row per listed agent: uuid, native agent, native
  session id, status, provider, title, cwd. `--json` prints objects with the
  same fields plus `parentAgentId`, `lastActivityAt`, and `lastUserMessageAt`.
  The tab-separated layout remains seven columns. Every helper below reads
  the records through it, so a layout
  change in a Paseo upgrade is fixed in one place.
- [agfi:paseo-ls-check]: compares `paseo-ls` with the daemon's own
  `paseo ls --global --json`. It fails when they list different agents, and
  only notes a status that differs, since an agent can finish between the two
  calls. [agfi:paseo-install] runs it after every install or upgrade and warns
  when it fails.
- [agfi:h-paseo-filter-pairs]: drops picker rows whose transcript belongs to a
  listed agent's native session.
- [agfi:h-paseo-agent-pairs]: the agents as picker rows, with the native
  transcript in the transcript column so the preview works unchanged, and a
  `🧭` badge (`paseo_agent_badge`).

Picker rows exclude records labelled `paseo.parent-agent-id` unless
`agent_session_fz_subagents_p=y`. The complete `paseo-ls` listing still
contains children so duplicate filtering also hides their native sessions.
For rows without transcript metadata, the stored activity timestamp supplies
the newest-first sort key and displayed timestamp. `agent_session_rows_sort=user`
uses the stored last-user-message timestamp as that fallback instead.

**A picker that shows Paseo agents shows each one once, as its Paseo row.** The
native row is dropped. Setting `agent_session_paseo_p=y` around
[agfi:h-agent-session-live-rows] turns both halves on; the resume pickers in
`docs/agent-usage-armed.md` and `agent-auto-continue-fz` use it. An archived
agent is not listed, so its native session is not hidden either: after a
reverse handoff, that session is an ordinary terminal one again.

A remote `PASEO_HOST` is refused, because the records are only on the daemon's
disk. Run these on the daemon host.

## Controls and recovery

```zsh
! 2paseo --no-switch                 # leave the current tmux client in place
! 2paseo --wait-exit --no-switch     # queue import, then exit the source yourself
! 2paseo --to ~/.claude              # move to another account (see above)
! 2paseo --to ~/.claude --skip-subagents   # ... without the subagent transcripts
! 2paseo --max-import-mb 900         # raise the import size limit (see Large sessions)
```

Automatic termination requires a source process belonging to the current user,
in the invoking shell's ancestry, with matching live-session identity. A shared
process owning other sessions is refused. A background session is refused.
When the live listing identifies a `decset-rewrite` proxy or a Node launcher,
the handoff resolves the native executable on the caller's ancestry. It retains
the launcher's identity for the live-session checks and signals the native
process, so a surviving child cannot keep writing the transcript. Both native
`claude` and the pnpm-installed `claude.exe` are recognized.
The worker uses SIGTERM for the exact validated PID, checks its start time to
avoid signalling a reused PID, and waits for exit. Source termination never
escalates to SIGKILL.
Failure before termination leaves the source running; failure afterwards prints
the native UUID for recovery. An import is never attempted while another process
still owns that transcript.

`--wait-exit` sends no signal and waits up to ten minutes. This is useful when
you want to end the source yourself. Automatic shutdown waits up to thirty
seconds. Both modes allow five seconds for exited native-writer records to
clear, and refuse import if a writer persists.

The selected daemon is local. `paseo_home` or `PASEO_HOME` chooses its home;
inherited `PASEO_HOST` is overridden. Profile aliases bind nondefault Claude
configuration directories and Codex homes to provider environment settings.
Aliases are merged into the local daemon's configuration atomically, preserving
existing settings. A conflicting alias or concurrent configuration edit is
refused before source termination.
Default Claude imports verify the daemon's default configuration directory.
The daemon cannot obtain an account profile merely from the import client's
environment. Model and effort follow the source session when its transcript
records them (see [Follow-up after import](#follow-up-after-import)).
Permission mode still follows the provider entry's default mode
(`paseo provider ls`), and other launch overrides of the original process are
not restored.

Private plans and results live under
`${XDG_STATE_HOME:-$HOME/.local/state}/agent-handoffs/paseo.*`.
`paseo_state_dir` overrides that parent directory. They contain paths and IDs,
not copied credentials, and remain for inspection and recovery. Worker output
stays in the named tmux session.

The implementation uses Paseo's [native import command](https://github.com/getpaseo/paseo/blob/main/packages/cli/src/commands/agent/import.ts)
and [provider profiles](https://paseo.sh/docs/custom-providers).
Terminal attachment is an [output observer](https://github.com/getpaseo/paseo/blob/main/packages/cli/src/commands/agent/attach.ts).

Provider labels can be customized in `agents.providers` in the private Paseo
configuration, followed by `paseo reload`. Handoffs preserve custom labels while
still checking that the provider's profile configuration matches.

When an imported provider duplicates a built-in entry, check both resolved
binaries, configuration homes, and active/archived session references before
consolidating. Existing conversations retain their provider entry ID. Preserve
an entry that serves a live conversation rather than deleting it or rewriting
the conversation's provider in stored state.

An enabled custom entry may extend a disabled built-in provider. Keeping the
imported entry, giving it a normal display label, and setting the duplicate
built-in entry's `enabled` to `false` leaves one enabled choice while preserving
resume compatibility. Save a private configuration backup, use `paseo reload`,
then verify provider availability and the live conversation. Provider changes
can apply without a daemon restart; unrelated restart-required paths reported
by reload are a separate issue.

Run the isolated checks with:

```sh
zsh -f zshlang/tests/paseo.zsh
zsh -f zshlang/tests/paseo-agents.zsh
python3 -m unittest discover -s python/tests -p test_paseo_handoff.py
```

The Python suite drives every external CLI through fakes that only log their
arguments. It also runs the model helper against a fake `@getpaseo/cli`
package, and skips those helper tests when Node.js is missing. The size
preflight tests use sparse files, so their hundreds of megabytes take no disk
space and are never read.
