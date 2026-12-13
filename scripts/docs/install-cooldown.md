# Install cooldown for unattended updates

Unattended installers fetch code from the network and run it with no one
watching. A release that a maintainer, or an attacker holding a maintainer's
token, publishes today is the riskiest one to take: compromised releases are
usually noticed and pulled within days. So these installers take only releases
that have been public for a while, the **cooldown**.

[agfi:install-cooldown-cutoff] computes it, so every installer handles it the
same way:

    install-cooldown-cutoff 7          # 2026-11-29T14:49:20Z, seven days ago (UTC)
    install-cooldown-cutoff --span 7   # "7 days", for uv (see below)

Each caller keeps its length in one variable, overridable from the environment.

## The cooldown never downgrades

The cooldown holds back *new* releases. It must not roll back a newer version
that is already installed, whether you installed it by hand, under `deus`, or
Paseo or the tool's own updater did. Every installer that picks a version by
cooldown or by pin first asks [agfi:install-keep-newer-p] `<installed>
<candidate>`, which succeeds when the installed version is strictly newer
(compared with zsh's `is-at-least`), and then keeps it. To roll back a broken
release on purpose, set `install_downgrade_p=y`:

    install_downgrade_p=y codex-install

uv already behaves this way: `uv pip install --upgrade --exclude-newer` and
`uv tool upgrade` under `UV_EXCLUDE_NEWER` keep an installed version newer than
the cutoff (checked 2026-12-13), so the uv paths need no extra check.

## `deus` overrides it

`deus <command>` sets `deusvult=y` (see `zshlang/basic/auto-load/memoi.zsh`),
the convention for "do it for real now, ignore caches". Under it the helper
prints nothing, and callers install the latest release instead and skip their
schedule gates. Use it when a fix you need has just been released:

    deus codex-install
    deus chronic-update

## chronic-update: weekly, seven days

[agfi:chronic-all] runs at every login on mb2, and from the launchers on the
servers. Its update part, [agfi:chronic-update], runs at most once a week: it
records its last run in `~/.local/state/chronic-update.last` (0600) and returns
early within `chronic_update_interval` seconds (default a week) of it. `deus
chronic-update` runs it anyway.

Its cooldown is `chronic_update_cooldown_days` (default 7):

- uv tools: `UV_EXCLUDE_NEWER="7 days"` around [agfi:uv-tools-upgrade]. uv
  writes the setting into each upgraded tool's receipt as a rolling span
  (`exclude-newer-span = "P7D"`), so a later manual `uv tool upgrade` keeps
  the same cooldown. Under `deus` it passes the current time instead, which
  lifts a stored span.
- pip packages: exact pins, treated as floors. [agfi:pip-pins-needed] drops
  every pin whose package is already at or above it, and the rest go through
  [agfi:pip-install-cooldown], which passes `--exclude-newer <cutoff>` to
  [agfi:pip-install] (`uv pip`). Plain pip has no such option, so on a host
  without uv it skips instead of installing without a cooldown.
- yt-dlp: [agfi:yt-dlp-update] with chronic-update's cooldown; see the next
  section.
- brew has no cooldown; `brew update` only refreshes formula metadata, but
  servers also run `brew upgrade`.

## youtube-dl: seven days, on every use

The [agfi:youtube-dl] function updates yt-dlp each time it runs, through
[agfi:yt-dlp-update] (`youtube_dl_autoupdate_p=n` turns that off). It takes
the newest release at least `yt_dlp_update_cooldown_days` (default 7) days
old, through [agfi:pip-install-cooldown], as chronic-update does. On a host
without uv it skips the update instead of taking the latest. `deus
youtube-dl ...` or `deus yt-dlp-update` takes the latest.

## codex-install: three days, from GitHub

[agfi:codex-install] no longer runs `chatgpt.com/codex/install.sh`. It installs
the same package to the same place itself: the newest stable `rust-v*` release
of `openai/codex` published at least `codex_install_cooldown_days` (default 3)
days ago, found through the GitHub API (`gh api` when it works, else curl with
no token). The archive `codex-package-<target>.tar.gz` must match its line in
the release's `codex-package_SHA256SUMS`, and that file must match the SHA-256
digest GitHub reports for it; a release without the file falls back to the
archive's own GitHub digest, with a warning, and one with neither is refused.
So is an archive with absolute or `..` paths, or without the known layout
(`codex-package.json`, `bin/codex`, `bin/codex-code-mode-host`,
`codex-path/rg`).

It unpacks into `~/.codex/packages/standalone/releases/<version>-<target>`,
points `current` there, links `~/.local/bin/codex` (and
`codex-code-mode-host` on macOS) through it, and takes install.sh's lock while
it does. It does nothing when that version is already selected, and keeps a
newer installed version (see "The cooldown never downgrades").
`codex_install_dry_run_p=y` stops after the checksum and layout checks.

Two differences from install.sh: it does not prune old releases (about 300M
each; delete unused ones under `releases/` by hand), and it removes
`auto-update-version`, as install.sh does for a pinned `--release`, which
keeps Codex's own background updater from jumping to the newest release.

[agfi:codex-m] still calls it once a day, and [agfi:chronic-update] once a week.
