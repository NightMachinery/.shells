## vcsh

You need to use `vcsh night.sh` instead of `git` to interact with this repository. Always ignore untracked files, and use `status -uno`.

The root of this git repo is at `~/` as it contains some dotfiles. But we only work with the files inside `~/scripts`; so the root of this project is `~/scripts`. I.e., when I say `./x`, I mean `~/scripts/x`, unless the PWD is otherwise specified.

- When you want to push changes that another computer pulls, ensures the sync happens through the same git remote.
- On the server `eva`, the clone is read-only: it pulls from GitHub over HTTPS without a login. Do not commit there; make the change on a Mac, push to `origin`, then run `vcsh night.sh pull --ff-only` on eva.

## Private Data: `~/witching`

This repository is public. Personal data and scripts that should not be
published go in `~/witching`, a private GitHub repository
(`NightMachinery/witching`) cloned on each Mac. People's names, personal word
lists and private helpers belong there, not here.

Keep the code here public and generic, and load the private part as an
optional **mix-in**: a file in `~/witching` that public code reads only when
it exists. For example, the emoji sticker layouts read
`~/witching/emoji/words.txt` for the words they offer to spell. So:

- Put the mechanism here and the personal data there. A Mac without the clone
  (or a stranger reading this repository) gets working code minus the
  personal parts, never an error.
- Check for the file and fall back quietly; do not hard-code the private
  content as a default.
- Commit and push `~/witching` like the other shared repositories, and pull
  it on the other Mac with `--ff-only`.

Credentials still go to `~/.privateShell` (append-only, see the global rules),
not to `~/witching`.

## Zsh

Read `./PE/Zsh.org`. When you think of something that needs to be in this file, suggest it to me, but don't edit the file yourself unless I tell you to.

Read all scripts in `zshlang/basic`. Reuse functions when possible, DRY.

To link to a zsh function from comments/docs, use `[agfi:function-name]`, not `[help:function-name]`.

## Org-mode Links to Files

In org files, link an org file or heading by ID (see Rules below). Link any
*other* file **outside the current directory** under a root that org registers
as a link abbreviation (`org-link-abbrev-alist` in
`~/doom.d/autoload/org/links/night-links.el`) with that abbreviation:
`[[NIGHTDIR:docs/bell-auto.md][bell-auto]]`, `[[nightNotesPublic:subjects/x.pdf]]`,
`DOOMDIR:`, `HOME:`. The private `org-general` skill has the full rules.

Anywhere else, use a `zf:` link and a zsh dynamic named directory, never a relative
`file:` path:

```org
[[zf:~\[cod\]/uni/papers/ExamplePaper/][the paper]]
```

**Escape the brackets as `~\[name\]`.** An unescaped `]` closes the link
early, so `[[zf:~[nt]/x][y]]` is silently mis-parsed. Org unescapes before
the handler runs, so [agfi:path-unabbrev] still receives a clean `~[nt]/x`.
This is the established convention in the notes.

`~[name]` is resolved by [agfi:path-unabbrev], which the `zf:` link handler
calls before opening. Names come from [agfi:aliasdir]; useful ones are `nt`
(`~/notes`), `cod` (`~/code`), `dom` (`$DOOMDIR`), `paper`, `base`, `dl`,
`tmp`, `jrl`, `cel`, `mu`.

`aliasdir` also registers each name with `hash -d`, so the bracket-free
form `~cod/php/php_playground` works too and needs no escaping. Both appear
in the notes; the bracketed form is the more common one.

**Fuzzy names resolve too, but they are not portable.** When a name is not a
registered `aliasdir`, [agfi:zsh_directory_name_1] falls back to
[agfi:ffz-get], a frecency lookup over recently used directories — so
`~[exampl]/` finds a paper directory with no alias defined. Handy
interactively, but it depends on a *machine-local* database. Measured:

```
                  laptop                          server
~[exampl]/   ->   ~/code/uni/papers/ExamplePaper/   <unresolved>
~[cod]/      ->   ~/code/                           <server home>/code/
~[nt]/       ->   ~/notes/                          <server home>/notes/
```

So for a link that is meant to last, use a registered name plus the explicit
path (`~[cod]/uni/papers/ExamplePaper/`): it resolves on every host, and to that
host's own path. Reserve the fuzzy form for throwaway or interactive use.

Why, rather than `[[file:../../../foo]]`:

- Counting `../` across trees is easy to get wrong and fails silently — org
  renders a broken link exactly like a working one. Two links written that
  way were off by one level each: from
  `notes/private/research/project/topic/`, `../../../../code/`
  resolves to `notes/code/` and `../../../public/` to `private/public/`.
- A relative link breaks when *either* file moves; a `zf:` link only breaks
  if the target moves.

Rules:

- Link an org file or heading by ID, `[[id:UUID][title]]`, even in the same
  directory: it survives moves and renames. Reuse the target's `:ID:` or add a
  drawer with a fresh lowercase UUID; the `org-general` skill has the details.
- Other same-directory or sibling files (images, Markdown) stay relative
  (`[[file:plot.png]]`). They are readable and move together with the file.
- `~[nightNotesPrivate]` and `~[nightNotesPublic]` are **not** named
  directories and resolve to nothing, despite the environment variables of
  those names existing. Use the `nightNotesPrivate:` and `nightNotesPublic:`
  link abbreviations instead.
- **Verify before committing.** A link is only durable if it resolves:

  ```zsh
  path-unabbrev '~[cod]/uni/papers/ExamplePaper/'
  emacsclient -e '(org-link-expand-abbrev "NIGHTDIR:docs/bell-auto.md")'
  emacsclient -e '(car (org-id-find "UUID"))'   #: nil means unresolved
  ```

  Check the printed path exists. Do not trust the link because it looks right.

## Brish

BrishGarden keeps persistent zsh shells, so it does **not** see zshlang edits on
its own. Run `brishz-restart` after changing any zsh code you intend to exercise
through `brishz`, `brishz2.dash`, or anything driven by them (agent hooks,
Hammerspoon bindings, iTerm triggers). Testing in a fresh `zsh -c` proves
nothing about what the garden is running.

## Hammerspoon

Hammerspoon watches `./hammerspoon/` and reloads its entire config the moment
any `.lua` under it changes. That is fine for a human saving one finished file
and bad for you: it loads your half-written module, and it leaves the *previous*
code's canvases and timers running underneath. The result reads exactly like a
real bug. One session lost a detour to a phantom colour fault that was only
stale canvases from a reload that landed between two edits.

So take a hold before editing any `.lua` there, and reload by hand when you
actually want to see your changes:

```
hs-reload-hold "what you are editing"       #: lasts until you release it
hs-reload                                   #: load your changes, when ready
hs-reload-release                           #: as soon as you are done
hs-reload-holds                             #: who is holding, and why
```

Source: `./hammerspoon/core/reload.lua` and [agfi:hs-reload-hold].

- Release as soon as you are done, including when you stop early or hand back
  unfinished. Releasing reloads for you — but only if nobody else still holds
  one, so you cannot yank the config out from under a parallel session.
- A crash cannot leave auto-reload off for good: the hold ends when your process
  does. Forgetting to release *can*, though, since nothing expires underneath
  you — so release it. `hs-reload-holds` says who is holding and why.
- Holds are per-session, keyed on `$CLAUDE_CODE_SESSION_ID`, so several agents
  can hold at once without interfering. They are the shared mode of the general
  hold mechanism — `service:hs-reload`, listed by `hold-status` alongside
  everything else — so do not delete files under `~/.night-holds/` that you did
  not create.
- A hold suppresses only the *automatic* reload. `hs-reload` and Hyper+Cmd+R
  always work, so this never stops you testing.
- `hs -c 'return hammerspoonReloadHeldBy()'` answers "why did my save not do
  anything" — suppression is silent by default.

### Calling Hammerspoon from a shell

From zsh, use [agfi:hammerspoon] (`hammerspoon -c '...'`). It passes `-q`,
gives `hs` an empty stdin, puts a timeout around it, and logs slow or failed
calls. Anywhere else, call the binary as `hs -q -c '...' </dev/null`:

- `</dev/null`, because with `-c` the client still reads stdin to its end
  when stdin is not a terminal. A background shell's stdin never ends, so
  the call hangs until killed and its answer is lost. This was most of the
  "Hammerspoon stopped answering" stalls; see
  `hammerspoon/docs/multi-monitor.md`.
- Wrap it in `timeout`. Right after a reload, the first calls can go
  unanswered for several seconds; retry rather than conclude Hammerspoon is
  wedged.
- A call the client gave up on may still run later, once Hammerspoon gets to
  it, so do not resend an action that has side effects just because the
  first call timed out. Check its effect first.

## Plugins
### Loading

We load our plugins manually in `zshlang/load-others.zsh`.

### Documentaion

If you want to document installation for a plugin, read the readme of another plugin first and use its style.

## Agent Instruction Files

The global instruction files the agents actually read — `~/.claude/CLAUDE.md`,
`~/.claude-work/CLAUDE.md`, `~/.codex/AGENTS.md`, and agy's
`~/.gemini/config/rules/agents-md-NN.md` (split to fit its 24 KB cap per file)
— are **generated**. Never edit them: they are overwritten on the next agent
launch. Edit the sources under
`./PE/Agents/` and run `agents-md-sync`, which the `claude`, `codex-m` and
`antigravity-m` launchers call for you; one sync refreshes every agent's file,
not just the caller's. `agents-md-doctor` reports what
each agent loads and whether anything has drifted. See
`./PE/Agents/readme.org`, which also explains why this is assembled rather than
symlinked or `@`-imported.

Which source to edit:

- `PE/Agents/AGENTS.md` — every agent, every host.
- `PE/Agents/agent-<name>.md` — one agent, every host. The `agent-` prefix is
  load-bearing.
- `PE/Agents/agent-claude-work.md` — the `claude-work` seat only. An *overlay*:
  it carries this tier alone, never the spine, which already reaches that
  profile as project memory from `~/.claude/CLAUDE.md`.
- `PE/Agents/hosts/<hostname>.md` — every agent, one host.
- `${nightNotesPrivate}/configs/agents/` — the same names again, for anything
  that should not sit in a public repository.
- `~/.agents.local.md` and `~/.<agent>.local.md` — one machine, untracked.
- `PE/Agents/disabled/` — parked; assembled into nothing.

Later parts win, so a machine-local file overrides the shared spine.

This file, `./AGENTS.md`, is the project instruction file for this repository
rather than a global one, and `./CLAUDE.md` is a symlink to it.

Commit instruction edits on their own, never mixed with code, in either case.
They change how every future session behaves, so they need to be reviewable
and revertible without dragging unrelated work along.

## Parallel Agent Sessions

Multiple agent sessions often work in this worktree at the same time. Follow this ownership discipline:

- Only commit files **you yourself edited in this session**. You know which files those are from your own conversation; never infer ownership from `status`. Some other rules ask you to commit prior edits first; you can do that as their own atomic commits when those rules apply.
- Treat any other modified files as another session's work in progress: do **not** commit, stage, stash, revert, or "clean up" those files. This **overrides** the general instruction to split-commit a dirty worktree before starting work.
- Commit with `vcsh night.sh commit-own -m "..." -- <file> ...` (see Concurrent Sessions in the global rules). Never use `commit`, `commit -a`, `add -p` or `stash`: the index and stash are shared between sessions.
- Immediately before committing, re-check `vcsh night.sh diff -- <files>`: if a file contains changes you did not make mixed with yours, stop and ask the user instead of committing.
- If your commit fails with "nothing to commit", a parallel session likely committed your files already. Verify via `vcsh night.sh log -p` that the committed content matches what you wrote, then continue; do not redo the work.
- If a file you need to edit already has uncommitted changes from another session, use your judgement on whether to ask the user before touching it.
- Some installers edit the dotfiles like `~/.profile` etc. automatically. If you detect such automatic insertions, ask the user to for confirmation to either revert or commit the modifications atomically.

