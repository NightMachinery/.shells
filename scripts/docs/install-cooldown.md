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
- pip packages and yt-dlp: `--exclude-newer <cutoff>` through
  [agfi:pip-install], which runs `uv pip`. On a host without uv, pip-install
  falls back to pip, which has no such option, and gets no cooldown.
- yt-dlp: the [agfi:youtube-dl] function still updates yt-dlp to the latest
  release each time it runs (`youtube_dl_autoupdate_p=n` turns that off).
- brew has no cooldown; `brew update` only refreshes formula metadata, but
  servers also run `brew upgrade`.
