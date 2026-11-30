# `done`: ending a session on purpose

`/done` is one skill, shared by Claude Code, Codex and Antigravity. It asks the
agent to check that the work is actually finished, write an executive summary,
and then end the session — leaving the summary on the screen the session was
using, rather than losing it with the TUI.

Two halves, and the split matters: the agent decides *whether* the work is
done, because only it knows what it was doing, and [agfi:agent-done] decides
*how* a finished session ends, because that turns out to be fiddly.

## One skill, three agents

The skill is a single tracked directory, `configFiles/agent-skills/done/`,
symlinked as a whole into each agent's skills directory by
[agfi:agent-skills-link]:

    ~/.claude/skills/done
    ~/.claude-work/skills/done
    ~/.agents/skills/done
    ~/.gemini/config/skills/done

The linker also reads `<name>/SKILL.md` from `~/notes/skills`, the separate
private `notes-skills` checkout. `note` lives there. A missing private checkout
is skipped; public skills keep working. Set `agent_skills_notes_dir` to override
that source, or to an empty string to disable it. `agent_skills_src_dir` still
selects the public source. Link creation, the doctor, and legacy Codex pruning
all use the same source discovery. Duplicate names across different sources
are reported before linking anything, rather than silently overriding a skill.

Moving a skill between sources requires updating its existing managed links:
the linker preserves conflicting links. Verify the old link target,
replace only that known managed link, and run the linker again. Unrelated
links and real files must be preserved.

Standalone skill repositories live under `${HOME}/code/skills/`, and the linker
does search it, through `agent_skills_repo_roots`. That needs to be a separate
mechanism from the roots below because its members are *repositories* rather
than skills. Most keep their skills in a `skills/` subdirectory, so
`<root>/*/skills` is globbed. A few repositories
are a single skill with `SKILL.md` at the repository's top, so the root itself
is searched too, and such a skill takes the repository's directory name. These
two layouts cover the convention, rather than each repository being wired in by
hand --- as `agent-subagents.zsh` still does for its own path. Put standalone
checkouts that should stay outside automatic discovery in
`~/code/skills/not-linked/`. The linker skips both skill layouts in this directory.

`agent_skills_extra_roots` is how a skill that cannot live in the public tree
gets linked anyway. It is an array of roots in the same
`<root>/<name>/SKILL.md` shape as the two checkouts, searched after them, and
it defaults to `~/.night-gcp/skills` --- the agent-facing half of the private
GCP configuration repository, whose runbook names the project, bucket and
instance and so cannot be published. A root that does not exist contributes
nothing, which is what lets one default serve every machine: on a host without
that repository the entry is silently skipped.

The array is guarded with `${+name}` rather than `${name:-default}`, because an
empty array and an unset one are indistinguishable under `:-` --- the default
would come back and there would be no way to turn the mechanism off. Set it to
`()` before the file loads to disable it, which is what the tests do so that a
host's own skills cannot leak into their fixture.

All three agents converged on the same format — `<dir>/<name>/SKILL.md` with
YAML frontmatter carrying `name` and `description`. In Codex CLI, invoke it as
`$done` or select it through `/skills`; Claude Code uses `/done`.
Antigravity describes `/<name>` invocation in its own
migrate-workflows skill, which exists to move people off its older
`~/.gemini/config/global_workflows/*.md` and onto skills, listing "first-class
slash command support" as the reason. So one file can serve every agent, and
the prose in it is the part worth getting right once.

Every seat gets a whole-directory symlink, `<dir>/<name>` pointing at the
skill's source directory, so sibling `references/`, `scripts/` and `assets/`
accompany `SKILL.md` and a skill can name them relative to its base directory.
All three agents follow such links:

- Claude Code documents symlinked skill folders in its
  [skills docs](https://code.claude.com/docs/en/skills). It reports the link
  path, such as `~/.claude-work/skills/<name>`, as the skill's base directory,
  and sibling files read normally through it.
- Codex documents its
  [discovery paths and directory-link support](https://learn.chatgpt.com/docs/build-skills#where-codex-loads-local-skills).
  Its user skills live under `~/.agents/skills`, independent of `CODEX_HOME`.
- Antigravity's documentation does not mention links, but `agy` 1.2.9 lists a
  directory-linked skill, expands it as `/<name>` in print mode, and reads its
  sibling files through the link.

To migrate an older installation:

```zsh
agent-skills-link
h-agent-skills-doctor
agent-skills-prune-legacy-codex
```

The last command removes only our exact old `CODEX_HOME/skills/<name>/SKILL.md`
symlinks after verifying their new directory-link replacements. It removes
empty per-skill directories, never recursively deletes anything, and preserves
`.system`, unknown skills, real files, unrelated symlinks and extra files in
old skill directories. The tracked sources remain intact. Normal launches
do not perform cleanup. A legacy client that only scans `CODEX_HOME/skills`
will no longer discover these skills after cleanup; use a current client.

### A target the linker does not recognise

Two shapes are not collisions, and the linker replaces them on its own,
saying so on stderr before it does:

- a dangling symlink at `<dir>/<name>`. Nothing sits behind it to lose, and the
  doctor calls it `DANGLING`;
- the file-link layout: a real directory whose only entry is a `SKILL.md`
  symlink to the source's `SKILL.md`, or to nothing. It carries none of the
  skill's sibling files, and the doctor calls it `FILE LINK ONLY`. The linker
  unlinks that `SKILL.md` and removes the directory with `rmdir`, which refuses
  if anything else has appeared in it.

Otherwise the linker only ever writes where it finds nothing. If something is
already sitting at a skill's place, it is reported on stderr, left exactly as
it is, and `agent-skills-link` returns non-zero. That covers, on every seat:

- a real file or directory, which is somebody's own skill of that name, or one
  an agent wrote itself. A directory holding a `SKILL.md` link plus anything
  else, hidden files included, counts as one;
- a symlink resolving anywhere other than the tracked source directory.

The repair is always manual: look at what is there, remove it, and re-run
`agent-skills-link`. The message names the source it expected, and
`h-agent-skills-doctor` reports the same thing as `WRONG TARGET` or
`UNTRACKED`. Nothing repairs itself on the launch path, because the linker
cannot tell its own leftovers from a file you meant to keep, and guessing wrong
loses your work.

A skill that moves between roots leaves a link to its old place behind. Once the
old path is gone that link dangles and is replaced automatically, but only then:
the **old source directory has to be removed from disk**. Untracked files -- a
`__pycache__`, a stray build artifact -- keep git from taking the directory with
the move, so the dead path stays resolvable and the old link keeps looking
plausible. `html-reports` leaving `~/notes/skills` for its own repository on
2026-09-17 did precisely this, and warned on every agent launch afterwards.

Codex normally detects skill changes automatically. Restart the client if its
picker remains stale; an already-running conversation's advertised skill list
may not refresh immediately. Directory links avoid duplicate copies, but the
tracked source must remain available at its linked location.

Regression checks: `zsh -f zshlang/tests/agent-skills.zsh` (isolated fixtures;
no real skill directories or agent sessions are changed).

The alternative was one file per agent in each agent's own preferred shape —
`commands/done.md` for Claude Code, `prompts/done.md` for Codex, a workflow for
Antigravity. That needs a generator, and it would have three copies of the
instructions to keep in step. Symlinks need neither.

Claude Code contributes two directories, not one: skills live under the config
home, so a skill installed in `~/.claude` is invisible to a work session. The
list of directories comes from [agfi:h-agent-skills-dirs], which reads the
seats from the generated profile tables, so a new seat needs nothing here. A
host without one of the agents contributes no directory and gets no link.

Antigravity's is the one path worth a note: its *conversations* live in
`~/.gemini/antigravity-cli`, but its *configuration* — hooks, MCP servers,
skills — is one level up in `~/.gemini/config`, which is also where the tracked
`hooks.json` is linked.

Installation happens in [agfi:h-agent-launch], next to the instruction-file
sync and for the same reason: an agent reads its skills at startup, so the
moment to make sure they are there is just before one starts. It costs a stat
per skill per directory. [agfi:agents-md-doctor] reports the links, and will
say `UNTRACKED` if an agent has replaced one with a file of its own.

## What `agent-done` does

    zsh -c 'agent-done' <<'SUMMARY'
    ...
    SUMMARY

In order: resolve which agent this is ([agfi:ai-agent-name]) and which session
([agfi:h-agent-done-id], which dispatches to the adapter that knows how that
agent exports its id); find its name from the live registry; write the summary
plus a header (see "The report" below) to a file under `$(h-agent-done-dir)`,
and copy it to `~/.agents/done/`; find the agent's own process; send it
`SIGTERM`; and arrange for the report to appear once it is gone.

### The report

New reports use `.org` and open in Org mode. The title and Session, Resume,
and Summary headings give the file structure. Session metadata uses Org
labeled bullets (`- Label: =value=`) and an inactive finish timestamp.
Multiline values, or values containing a verbatim
delimiter, use nested example blocks. Each resume command has its own labeled
Zsh source block. The supplied summary is Org text. Plain paragraphs and lists
remain readable in a terminal pane.
`agent-done-reports` lists both Org reports and older `.txt` reports, newest first.

The header is there for whoever decides, later and often from another shell,
whether to carry on. So it records every id that finds the session again,
and then the commands that resume it. [agfi:h-agent-done-report] writes it:

- Seat, Agent (`claude`, `codex` or `agy`) and Session ID;
- Paseo agent and Paseo provider, plus Paseo subagents,
  its direct subagents with their status and title, since the archive takes
  them down with it;
- Paseo parent, for a session that merely runs under a Paseo agent, having
  inherited `PASEO_AGENT_ID` from it (see "Which agent" below);
- Background session, the short id of a background Claude Code session, and tmux pane,
  the tmux pane it ran in;
- Transcript, Working directory, Ended, Report and Copy.

The Resume section ([agfi:h-agent-done-resume-help]) has each heading immediately
followed by its `zsh` source block, without a blank line or description.
`:eval never` keeps these
copyable commands from running as part of an Org export. For example:

```org
** Paseo: continue the conversation
#+begin_src zsh :eval never
paseo send <agent-uuid> 'your next message'
#+end_src

** Zsh session helper
#+begin_src zsh :eval never
agent-session-resume /path/to/transcript.jsonl
#+end_src
```

The agent's own line ([agfi:h-agent-done-resume-native]) is the bare binary
plus the environment variable that selects the seat (`CLAUDE_CONFIG_DIR`,
`CODEX_HOME`), read from the shell `agent-done` runs in, which inherited it
from the agent. So it works from any shell, zsh or not. Antigravity is the
exception: its accounts are separate homes that only the per-account launcher
sets up, so its line names that launcher (`agy-<account> --conversation <id>`).
The Zsh session helper goes through our own launchers instead, which pick the
seat from the transcript and repaint the pane cues. A session in a tmux pane also
gets a tmux subsection with the `prefix-r` keybinding in inline verbatim,
and one whose Paseo pin was lifted gets a separate `paseo-keep` block that
puts it back. Keybindings and explanatory text stay outside shell blocks.

The copy goes to `agent_done_copy_dir`, `~/.agents/done/` by default, next to
the agents' other shared state (`~/.agents/runs`, `~/.agents/skills`), which
is where an agent or a person looks first. It is a plain copy, byte for byte:
the original stays where `agent-done-reports` and the dead-pane picker look
for it, and either survives the other being deleted. A failed copy is reported
on stderr and ends nothing.

### Clickable desktop notifications

Background and Paseo completion alerts come from `Agent Done.app`, with its own
emerald report/checkmark icon and macOS notification settings. Install with
`notif-app-install done`; a missing app is also installed on the first alert.
It respects Do Not Disturb unless `notif_ignore_dnd_p=y` is set explicitly.
Each report has its own notification group, so finishing another session does
not replace an unread report alert. Agent Bells dismissal does not clear them.

The card uses the session title shown in Paseo, taken only from the record
verified to belong to this native session. Otherwise it uses the native
transcript title (or “Session complete” when unnamed). It has
one body line, such as “Codex · View report”. The app icon supplies the identity;
file paths, glyphs, subtitles and image attachments stay off the card. Detailed
paths remain in the report and the message sent to Telegram when enabled.

Clicking runs [agfi:h-agent-done-open-report] in the installed Zsh, found with
`whence -p zsh`. It calls `zopen` on the original `.org` report, with its path
passed as a separate argument. Apple's `/bin/zsh` lacks the PCRE module this
shell setup needs and cannot reliably load the opener.

The opener reads the frontmost app through Hammerspoon and supplies
`front_app_cached` to `zopen`'s existing Emacs focus step. Agent Done therefore
does not need Automation access to System Events. Archive failures use the same
click action, with “Could not archive session” and “Report saved · View report”
on the card. See [notification-apps.md](notification-apps.md) for setup and
permission checks.

### agent-desk

Where [agent-desk](agent-desk.md) is installed, the report gains a section
"Open questions on agent-desk" listing the session's unanswered blocked
questions, found with [agfi:h-agent-done-desk-open]. Then
[agfi:h-agent-done-desk-file] files the session's end as a done event, with
the summary and the report path, which also sets the node's status to
"Finished; see report.". When the desk accepts it and its config names a
`notify_command` ([agfi:h-agent-desk-notifies-p]), a background or Paseo
session skips its own Agent Done card: the Agent Desk card is the one
notification, and clicking it opens the same report. A session the desk
refuses (a worker with a parent agent) keeps the Agent Done card. Neither step
refuses or ends anything.

`--dry-run` resolves the target, saves a report, and prints what it resolved.
It does not arm a watcher, change tmux options, unregister auto-continue, or
terminate anything.

Codex detection accepts `CODEX_THREAD_ID` and the older `CODEX_SESSION_ID`,
as well as `CODEX_SANDBOX` and `AI_AGENT=codex*`. An elevated/full-access tool
shell can lack the sandbox marker while still belonging to a conversation.
These inherited markers identify agent context, not process ownership or a
security boundary. Test with `zsh -f zshlang/tests/agent-detection.zsh`.

Pane ownership is checked by [agfi:h-tmux-pane-of-pid]: walk the agent PID's
ancestors and match them against tmux's live `pane_pid` values. This recovers
the owning pane even when `TMUX` and `TMUX_PANE` are missing. It also crosses
terminal proxies: the pane's outer TTY, not the proxy's inner TTY attached to
the agent, is where the closing report belongs. No active-pane, session-name,
or working-directory guess is used. The resolved socket path is passed to the
detached watcher explicitly, since pane IDs are unique only within a server.

An inherited `TMUX_PANE` must agree with the ancestry match. Conflicts,
multiple matches, incomplete process inspection, and a tmux ancestor whose
pane cannot be queried are errors, not evidence of being outside tmux. Missing
pane TTY/socket metadata is also an error. The summary is still saved, but
`agent-done` returns 2 without unregistering
auto-continue, scheduling a watcher, or terminating anything. Ownership is
checked again after writing the report and before the shutdown steps.

The tradeoff is a few process queries and conservative refusal when inspection
is unavailable. The helper queries the server selected by `TMUX`, or tmux's
default socket when it is absent. A non-default socket with lost environment
markers is not searched for automatically: restore the correct `TMUX` value
before retrying. It never scans other users' sockets. Detached/reparented jobs
cannot be associated with a historical pane through ancestry alone.

For a read-only check inside an agent shell:

```zsh
ai-agent-name
h-tmux-pane-of-pid "$(h-agent-done-pid "$(ai-agent-name)")"
```

The pane helper prints a pane and returns 0 on success, returns 1 when complete
ancestry has no tmux context or matching pane, and returns 2 on uncertainty.
For the full resolver, `agent-done --dry-run 'test summary'` additionally saves
a report and prints the PID, pane, TTY and socket without ending anything.
Regression checks use isolated fake process/tmux commands:
`zsh -f zshlang/tests/agent-done-detection.zsh`.

A background Claude Code session -- `claude --bg`, or one backgrounded from the
agent view -- has no pane and no tty to leave the report on, and its pid belongs
to the daemon's pty host. `agent-done` recognises one through
[agfi:h-claude-code-bg-find], ends it with `claude stop` (which keeps the
conversation attachable and resumable) instead of a signal, and announces the
report file with a notification; `agent-done-reports` lists it as usual. See
"Background sessions" in `agent-sessions.md`.

### Paseo agents

A session that Paseo runs belongs to the Paseo daemon, not to a pane: the
agent is a headless child of `Paseo Daemon`, while its tool shell still
inherits `TMUX` and `TMUX_PANE` from wherever the daemon happened to be
started. The pane checks above therefore found a tmux context with no pane
owning the agent and refused, correctly, which is how `/done` used to fail
under Paseo.

Paseo's own way of ending an agent is to archive it: `paseo archive --force`
interrupts its turn and takes it off the active list, keeping its history. Its
app keeps the conversation readable, so there is no screen to put the report
back on. `agent-done` therefore skips the pane logic for a Paseo agent, saves
the report as always (with a `paseo:` line naming the agent), announces it
with a notification, as for a background Claude Code session, and archives the
agent with [agfi:h-agent-done-paseo-archive], detached with
[agfi:awaysh-sure], because the turn it interrupts is the one running
`agent-done`. A failed archive is announced too, with its output in
`<report>.archive.log`.

**Bringing it back.** The CLI (0.10.2) has no `unarchive` verb, but it does
not need one: every surface that acts on an archived agent unarchives it
first (`unarchiveAgentState` in the 0.10.3 server). `paseo send <uuid>`
unarchives the agent and runs the message as a turn. `paseo import --provider
<provider> --cwd <dir> <session-id>` revives the same agent, uuid and history
intact, without a turn, provided `--cwd` matches its recorded directory;
for an import of a session whose agent is archived, the server unarchives
that agent rather than making a new one. Both are in the report's resume
block, and both were read from the server's source rather than tried on a
live agent. The native session is untouched as well, so the agent's own
resume also works, outside Paseo.

**Which agent.** `PASEO_AGENT_ID` is not evidence on its own: everything a
Paseo agent starts inherits it, a `claude` it opens in a tmux pane included,
and archiving on that evidence would end the parent.
[agfi:h-agent-done-paseo-id] accepts it only when that agent's record
([agfi:paseo-ls]) names this very session as the native one it runs. Anything
else takes the tmux path, and the inherited id is also kept away from
[agfi:agent-auto-continue-off], which would otherwise unregister the parent.

**Pins.** A pin ([agfi:paseo-keep]) protects an agent from bulk and
cascading archives (`docs/paseo-archive.md`). `/done` is neither: it is the
explicit end of this one agent. So `agent-done` lifts the agent's own pin
with [agfi:paseo-unkeep] before anything else changes, and the report's resume
block names the `paseo-keep` that puts it back. A pin that will not come off
(the helper is missing, or the CLI fails) is a refusal like the ones below.
`--dry-run` only says it would unpin.

**When it refuses.** An archive cascades to the agent's subagents, at any
depth. A running one would be interrupted along with it, and a pinned one
would be archived despite its pin. In either case
[agfi:h-agent-done-paseo-blocker] says why, the report is still saved, and
`agent-done` returns 2 having ended nothing.

`agent-done` also disables the ending session's auto-continue registration
using [agfi:agent-auto-continue-off]. Finishing a work turn in a live Paseo
agent requires no registration cleanup. See [auto-continue for
Paseo](paseo-auto-continue.md).

## Why the summary needs all this

A TUI draws on the alternate screen. When it exits, the terminal restores what
was there before, so everything the agent printed — the summary included — is
gone at exactly the moment the user wants to read it. Writing the summary into
the transcript instead is worse: it is precisely the file nobody opens.

So the summary is written to a file, and something *outside* the agent puts it
back on the screen afterwards. Under tmux that something is
[agfi:h-agent-done-watch], run by the tmux server (`run-shell -b`), which
survives the pane by construction. It waits for the agent's process to go
(`agent_done_wait_s`, 20s, then `SIGKILL`), and then:

- `respawn-pane -k` replaces the pane's dead shell with the script that shows
  the report (see the next section). This is also what kills the pane: `-k`
  takes out whatever is still in it.
- `remain-on-exit` was turned on *before* anything was killed, so when that
  `cat` returns, the pane stays on screen with the report in it and tmux's own
  `Pane is dead (status 0, ...)` line beneath. `kill-pane` would have taken the
  report away along with the pane, which is the opposite of the point.

## Restarting the pane resumes the session

tmux gives a pane one command slot, and `respawn-pane -k` — `prefix-r` in this
configuration — re-runs whatever the pane last ran. Left alone that would mean
re-printing the report, so the command the dead pane is left holding is a small
generated script, `<report>.pane.sh`, that does two different things:

- first run: mark itself as shown, clear the pane, `cat` the report, exit. The
  pane dies with the summary on it, as before.
- any later run: `cd` to the session's directory and resume it.

Resuming does not restore the directory on its own, which is worth stating
because it looks as though it should: [agfi:claude-code-session-resume] runs
the launcher wherever you are and only *warns* when that disagrees with the
session's project, and Codex's and agy's resume verbs do not even warn. So the
script `cd`s first — and to the session's own directory, not the pane's.

Nothing is inferred to find it: every agent records the cwd in its transcript,
and `agent_session <agent> meta <transcript>` prints it as the third field for
all three. [agfi:h-agent-session-dir] asks for exactly that — the same
resolver the resume helpers themselves use, so the directory this report names
and the directory a resume lands in cannot disagree. Two fallbacks stand
behind it, in order: Claude Code's project directory, which
names the directory a session started in with every non-alphanumeric character
replaced by a dash — lossy, since `-Users-evar-my-dir` could be two different
paths, so it is accepted only when the result really is a directory — and then
the pane's own path. The report's Working directory field shows whichever won,
so it names the place a resume will land, and `agent_done_cwd` overrides all three.

The pane's path is a genuinely different answer, not a cheaper one. This
feature was written in a session that had been restarted into a scratch
directory: the pane said the scratch directory, the transcript's project said
`~/scripts`, and the recorded cwd said the scratch directory too — because
that is where the session really was working. Recorded wins, which is why the
answer can be checked rather than argued about.

Resuming goes through [agfi:agent-session-resume], which resolves the agent
from the transcript path and calls that agent's own launcher. So a work session
comes back on the work seat with its cues repainted, and none of this needs to
know which agent it just ended. A session whose transcript could not be
resolved gets an interactive shell instead, which is still better than the same
report twice. `agent_done_resume_cmd` replaces the resume outright — the escape
hatch for resuming with extra flags, and how the branch is tested without
starting a real session.

For a pane managed by tmux-subagents, the generated script also exports
`AGENT_SESSION_REUSE_PANE`, pointing at its private launch state. The local
resume wrapper verifies that the transcript ID matches before delegating to the
portable pane runner, preserving the original profile, flags and notification
hooks. The transcript resume line stays unchanged for dead-pane picker parsing.
An explicit `agent_done_resume_cmd` bypasses this managed-state behavior.

Since the resume helpers now `cd` on their own
([agfi:h-agent-session-resume-run]), the script's own `cd` is belt and braces:
it also covers the shell that a session with no resolvable transcript falls
back to.

`remain-on-exit` stays on for that pane afterwards, so the loop holds: quit the
resumed session and the pane dies visibly again, and `prefix-r` brings it back.

These panes are findable rather than only stumbled upon:
[agfi:fftmux-agent-all] (`fftaa`) lists them beside the live sessions with a
💀, and picking one puts you in the session with the report still on screen,
from where `prefix-r` is unchanged. It recognises such a pane by the command it
is left holding and reads the transcript back out of the script's resume line,
so the shape of that line is now a consumed contract and not only something the
pane runs. See "The sessions `/done` has ended" in `agent-sessions.md`.

The one thing that destroys them is `tzkill` ([agfi:tmuxzombie-kill]), which
clears every dead pane on the machine without asking what it was.

Outside tmux there is no pane to respawn, so the watcher writes the report to
the terminal directly. Two details make that work. The terminal is found from
the *agent's* process (`ps -o tty=`), not from the calling shell: the shell an
agent runs its tools in generally has no controlling terminal at all, so it
cannot name the terminal the session is attached to. And the watcher is
detached with [agfi:awaysh-sure] (`setsid zsh -c`), because it has two deaths
to outlive — the skill invokes `agent-done` on the right of a pipeline, so that
shell exits immediately, and an agent commonly takes its whole tool-shell tree
with it when it exits.

The reports are kept: [agfi:agent-done-reports] lists them newest first and
[agfi:agent-done-report-last] prints the newest, so nothing is lost if the
terminal is closed before anyone reads it. They live next to the session
registry rather than under `~/tmp`, which gets swept — see
[agfi:h-agent-session-registry-dir] for the time that mattered. Each also has
a copy in `~/.agents/done/`.

## The pane cues

The launcher paints per-seat cues on the pane (see `claude_code_usage.md`), and
undoes them in an `always` block on the way out. A killed pane never reaches
that block, so `agent-done` calls [agfi:h-claude-tmux-cues-teardown] itself
first. Most of those cues are pane options and die with the pane anyway; the
border row is a *window* option and does not, so without this the window would
be left with a border line labelling a session that no longer exists — on a
dead pane, no less.

The seat is not lost by removing the row, only moved: the report's header
carries a Seat field. That is the right place for it once the session is
over — the border says which session is *live*, and this one is not, but which
account did the work is worth recording.

## Two tmux behaviours worth knowing

Both were found by probing a throwaway session, and both look like bugs in your
own code until you know them:

- **The first line a respawned pane prints is swallowed.** `printf
  'ALPHA\nBETA\n'` in a respawned pane shows only `BETA`. The report is
  therefore preceded by a newline, so the line that gets lost is a blank one.
- **`respawn-pane` reuses the pane's screen.** Without an explicit clear the
  report starts wherever the previous shell's prompt left the cursor. The clear
  is `ESC[H ESC[2J` written by `printf`, not `clear`, which would need a `TERM`
  the tmux server may not have.

## Dead ends

- **`kill-pane` instead of `remain-on-exit`.** Obvious, and wrong: it removes
  the pane, and the summary with it. The requirement was a *visible* dead pane.
- **Backgrounding the watcher with `&!`, then with a double fork.** Neither is
  reliable when the invoking shell is a pipeline subshell that exits at once.
  `setsid` is what actually detaches, and the repository already had a wrapper
  for it.
- **A long red herring:** the watcher appeared to fail in the probe pane for
  several rounds, and none of the launcher changes seemed to help. The pane's
  interactive zsh had loaded the function at startup and was still running the
  *old* copy. When probing a zsh function in a long-lived shell, re-source the
  file in that shell — or restart it — before believing the result.
- **`tty` in the agent's tool shell.** It fails there (no controlling
  terminal), which is why the terminal is read off the agent process instead.

## Knobs

All dynamically scoped, all read with [agfi:bool] where they are boolean:

- `agent_done_wait_s` — how long the agent gets to exit before `SIGKILL`; 20.
- `agent_done_dry_p` — same as `--dry-run`.
- `agent_done_agent`, `agent_done_pid`, `agent_done_tty`, `agent_done_cwd` —
  override what would otherwise be detected. These exist for testing, and are
  what let a probe run the whole path against a `sleep` standing in for an
  agent. The PID must still have inspectable ancestry; a TTY override does not
  bypass pane-ownership checks.
- `agent_done_resume_cmd` — what `prefix-r` runs in the dead pane instead of
  the default resume.
- `agent_done_copy_dir` — where each report is copied; `~/.agents/done`. An
  empty value turns the copy off.
- `agent_skills_link_verbose_p` — say which links were made.
- `agent_skills_src_dir`, `agy_config_dir` — where the tracked skills are, and
  where Antigravity's configuration is.
- `agent_skills_notes_dir` — private skills source; defaults to `~/notes/skills`.
  An explicitly empty value disables it.
- `agent_skills_codex_dir` — override the shared Codex user-skills directory;
  defaults to `~/.agents/skills`, not `CODEX_HOME/skills`.
