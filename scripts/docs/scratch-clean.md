# scratch-clean

A weekly job that clears old entries out of a scratch directory, so files made
for one task do not pile up for months.

```sh
~/scripts/launchers/scratch-clean/scratch-clean.zsh ROOT          # report only
~/scripts/launchers/scratch-clean/scratch-clean.zsh ROOT --apply
~/scripts/launchers/scratch-clean/install-scratch-clean.zsh ROOT  # every Sunday at 04:40
~/scripts/launchers/scratch-clean/install-scratch-clean.zsh --uninstall
```

An entry is a direct child of `ROOT`. One that nothing has changed in for 14
days moves to `ROOT/.scratch-trash/<date>/`, on the same drive, and is deleted
by the first run at least 30 days later. To undo a move, move the entry back
before then. Moving it back does not make it new, so add it to the keep list
too.

## What stays

- Anything named in `ROOT/.scratch-keep`, one name per line; `#` starts a
  comment.
- `AGENTS.md` and `CLAUDE.md` directly in `ROOT`: they tell agents these rules.
  Links to them in `ROOT/.scratch-trash/` stay too, since only its dated folders
  are ever deleted. Write them by hand; the installer does not.
- An entry a program has a file open in.
- An entry with git work that exists nowhere else: uncommitted or untracked
  files, a stash, or commits on no remote. Linked worktrees, and repositories
  that have them, stay as well: remove those with `git worktree remove`. Files
  that git ignores do not count.
- An entry that cannot be searched or checked.

Age is the newest change time (ctime) of anything inside. Modification times
would mislead: unpacking an archive sets them to old or even future dates.
Reading a file does not count as a change. Symbolic links are never followed.

The script does nothing when `ROOT` is missing, so an unplugged drive is
harmless. `scratch_clean_days` and `scratch_clean_trash_days` override the two
periods. The log is `~/Library/Logs/scratch-clean.log`.

macOS does not let a launchd job read an external drive, so the job hands the
script to BrishGarden, which has the access (see
[macos-workstation.md](macos-workstation.md)). When BrishGarden is down, that
week's run fails and the log says so. A `keep` line in the log also tells you
why an old entry stayed.

Needs GNU find (`gfind`, from Homebrew's `findutils`).
