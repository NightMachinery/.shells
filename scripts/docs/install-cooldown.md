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
