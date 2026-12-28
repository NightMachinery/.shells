# A new macOS workstation

Every Mac runs the same startup launcher, `launchers/various-darwin.zsh`, which
[agfi:ivy] calls from Kitty. Machine-specific choices sit behind host predicates
in it ([agfi:isMB2], [agfi:isScion]); add one for a new Mac. Only private
services and settings belong in `~/.startup..private..zsh`.

Keep `return 1` in the host-local `~/.nightsh_private_first` while installing
dependencies. It defers the full shell;
`nsh` loads it explicitly for a bounded smoke test. Use the destination account's
home directory. Do not copy another user's absolute `/Users/...` paths.
Restart BrishGarden after enabling full shell loading: workers started while
loading was deferred also need the full shell. Verify an actual `brishzgo` call.

Install Homebrew's core GNU tools, Zsh, vcsh, Redis, Go, uv, Python and tmux.
Resolve the GNU parallel/moreutils conflict with the link order in `setup_misc`.
Compile `setup/terminfo-24bit.src` with `tic -x -o ~/.terminfo`, then run
`setup/setup_go` in the loaded Night shell; it builds every local Go program. A
missing one shows up as "permission denied", because every directory under
`~/scripts` is on `PATH` and zsh finds its source directory instead. Install the
Go command `github.com/NightMachinary/prefixer` as well, since shell error
formatting uses it. Record the source binary's module version with `go version -m`
when matching an existing installation.
Install BrishGarden as an isolated uv tool as described in
[python-envs.md](python-envs.md). The old `setup.basic` and `setup_macOS.zsh`
include large optional and obsolete installs; review them before running.

## Security hardening

The full list, shared with Linux hosts, is "Security hardening" in
[setup/bootstrap/README.org](../setup/bootstrap/README.org). On a new Mac:

- Install gitleaks into `~/.local/bin`. `brew install gitleaks` works where
  Homebrew has bottles; on an older macOS without them, download the
  `darwin_arm64` tarball from the gitleaks releases page and check it against
  that release's checksums file with `shasum -a 256 -c` before unpacking.
  Then run `night-git-hooks-install`, which installs the secret-scanning
  pre-commit hook and the pinned post-pull hooks for `vcsh night.sh` and
  `~/doom.d`. Bypass one commit with `--no-verify`.
- Set `gpg.program` to the absolute path of this Mac's gpg in the untracked
  `~/.gitconfig.local`, for example
  `git config --file ~/.gitconfig.local gpg.program /opt/homebrew/bin/gpg`.
  A Mac that signs commits with SSH does not need it.
- Use Homebrew's git, not Apple's 2.39, which the shared
  `safe.bareRepository = explicit` setting stops inside `.git` directories.
- If the Mac has a second user account, run `chmod 700 ~`.
- A new shell warns in one line when `sudo`, `ssh`, `gpg`, `git` or another
  security-critical command resolves outside the system and Homebrew bin
  directories. Check that a fresh interactive shell prints nothing.
- Run `night-sudo-dialogs-install` in a terminal. See
  [Sudo dialogs](#sudo-dialogs).
- Doom Emacs has its own list in `~/doom.d/bootstrap/README.org`.

## Sudo dialogs

When sudo has no terminal (an agent, a GUI-launched tool) it runs the
*askpass*, the program named by `SUDO_ASKPASS`. Here that is
`/usr/local/libexec/night-askpass`. It asks for Touch ID, showing the sudo
command in the sheet, and falls back to a password dialog (`pinentry-mac`,
else `osascript`). Interactive local shells send plain `sudo` through it as
well ([agfi:night-sudo-touchid]).

Install it with [agfi:night-sudo-dialogs-install] (`--check` only reports).
It puts three root-owned pieces in `/usr/local/libexec`, in one root step:

- `night-askpass`, a copy of `configFiles/askpass/night-askpass.py`;
- `night-askpass-touchid`, built from `swift/night_askpass_touchid.swift`,
  ad-hoc signed with the hardened runtime;
- `pinentry-mac.app`, a copy of Homebrew's.

They are copies, not links into this repository, because each one sees the
sudo password, and anything running as the user could rewrite a user-owned
file. The installer also removes the old `claude-askpass` link. Re-run it
after pulling changes to either source; it skips the root step when every
copy is current.

When no password is stored, or the helper was rebuilt, the installer then
runs `/usr/local/libexec/night-askpass-touchid setup`, which asks for the sudo
password, checks it with sudo, and asks again until sudo accepts it. It stores
it in the login keychain (service
`night-askpass-sudo`), readable without a prompt only by that binary,
identified by its code hash, so a rebuilt binary (after a source or compiler
change) needs it stored again. Without a terminal the installer only says to
run `setup`. `remove` deletes the stored password; `check` prints the
helper's safety checks; `verify` says whether the stored password is still the account's.

[agfi:night-sudo-dialogs-doctor] checks both at once, with no root, Touch ID or
dialog: that the installed copies are current, and that the stored password
is correct. Run it after changing your login password.

These dialogs are owner interactions; do not invoke them during unattended
setup. Touch ID for sudo in a terminal is a separate mechanism,
[agfi:sudo-patch-touchid-darwin] (PAM's `pam_tid`).

Why store the password at all, when `pam_tid` needs none? An askpass must hand
sudo the password itself; it cannot answer "Touch ID passed". And `pam_tid`'s
own sheet does not show the command being run, which is the point when an
agent is the one asking. The stored password buys that sheet.

`pam_tid` also means setup cannot check the password with `sudo -S -v`: sudo
would accept a Touch ID and never read it, storing a typo. Setup checks it
against the account in Open Directory instead.

## Hide desktop icons

On macOS 14 or later, run [agfi:finder-hide-desktop-icons]. It hides icons on
the regular desktop and in Stage Manager, and stops wallpaper clicks from
revealing the desktop outside Stage Manager. Deliberate Show Desktop actions
can still reveal the icons. The helper does not restart Finder or change
its `CreateDesktop` preference.

To undo these changes, use **System Settings → Desktop & Dock → Desktop &
Stage Manager**. Re-enable **Show Items** for the modes you want and set
**Show Desktop** to **Always on Wallpaper Click** if you want click-to-reveal
back.

[agfi:finder-hide-desktop-icons-v1] is the old, more disruptive method: it
disables the Finder desktop and restarts Finder. If you previously ran it and
want the Finder desktop back, run
`defaults delete com.apple.finder CreateDesktop && /usr/bin/killall Finder`
before switching to the new helper.

## SSH aliases and workstation identity

Reconcile `~/.ssh/config` separately from the shared shell repository. Tailnet
discovery supplies device names, but SSH aliases can also specify a different
login name, a nonstandard port, a jump host or a dedicated identity. A missing
alias can therefore break remote tools even when the peer is online.

Preserve the destination's existing routes and use its own default SSH identity.
Adapt source-machine home paths and the `self` login to the destination. Keep
dedicated account keys distinct; restoring an alias does not register a new
machine's key with its server. Regenerate cloud host includes locally when the
cloud tooling is configured. Keep global Include directives before the first
Host block, so they do not inherit a host-specific condition. Create the
configured control-socket directory.

Check network-relative proxy commands too: another Mac's default gateway may
be a different device. A LAN-first route can use a short connection timeout and
fall back to the peer's tailnet address when the local LAN route is unavailable.

Place specific host settings before catch-all defaults: SSH takes the first
value for most options, while `IdentityFile` entries accumulate. Back up the
current configuration and validate every restored literal alias with `ssh -G`
before replacing it. Compare effective `hostname`, `user`, `port`, `proxyjump`
and `identityfile` settings. Verify host trust against an already trusted host
key, then perform a batch-mode connection from the new Mac itself. Successful
access from the original Mac does not validate the new Mac's configuration or
authentication.

## Development environment

A working shell does not verify the development environment. Track runtimes,
repository helper programs, Python libraries and isolated tools separately.
Install the build prerequisites explicitly:

```zsh
brew install go node uv ruby cmake ninja pkgconf pnpm
npm install --global bun
```

Install stable Rust through rustup using its minimal profile and
`--no-modify-path`, then add `rustfmt`, `clippy` and `rust-src`. The shared shell
already includes `~/.cargo/bin`; avoid a second Homebrew-managed Rust toolchain.
Review `setup/setup.cargo` and build its required programs, recording each failure.
Its legacy `input_lang_get_icon` depends on a nightly-only crate and can fail
with stable Rust. The current shell uses [agfi:input-lang-get-icon]; do not
install another toolchain solely for the unused legacy binary.
Beyond the local programs in `setup/setup_go`, the shell uses `ntagcolor`,
`jalalicli`, `ntom`, `possiblycat` and `prefixer` from `setup/ins_go`.

Install Homebrew's `perl`, then run `setup/setup_perl.zsh`. It installs the Perl
modules the shell uses, including `ansifold`, which the pagers use to wrap text,
and links `ansifold` into `~/bin`. Apple's Perl would need root for them.

Follow [python-envs.md](python-envs.md) for libraries in Miniforge's `py314`
environment and commands in isolated uv tool environments. Download the native
Apple Silicon Miniforge installer and its **versioned** checksum asset from the
same release; verify it before batch installation with `-b -p ~/miniforge3`.
Create `py314` with Python 3.14 and pip from conda-forge. Avoid shell-init commands
that rewrite tracked dotfiles. In host-local configuration, ensure
`~/.local/bin` and `~/miniforge3/envs/py314/bin` precede Homebrew. A
`~/.nightsh_private_first` that prepends Homebrew on every load can make
`python` and `python3` select different environments.

Miniforge supplies `conda` and `mamba`; it does not require a second micromamba
installation. Verify both managers and run Python from `py314` through the
manager as well as through the shell's PATH. The older Unix bootstrap's
micromamba recipe is an alternative environment layout, not an additional
required install on a Mac already using Miniforge.

Install library manifests one requirement at a time into that environment,
including the applicable Jupyter and script-specific manifests. Record failed
requirements, then run `uv pip check --python ~/miniforge3/envs/py314/bin/python`.
Install `python/uv-tools.txt` with managed interpreters through [agfi:ins-uv-tools].
Entries with editable local paths require those source repositories first;
record them separately instead of silently skipping them. Keep a working
BrishGarden environment intact while installing unrelated tools.

Validate from a fresh interactive login shell: print `sys.executable` for both
`python` and `python3`, import the required libraries, and run a small compiled
program with Go, Rust, C/C++ and Java. Check Node, Bun, pnpm and Ruby too. Verify
actual helper commands and isolated-tool entry points, not only package-manager
exit codes. Keep installed, validated and deferred entries distinct.

For remote scripts, upload the whole file before executing it with SSH stdin
closed. An installer reading a script's shared stdin can consume later commands.
Require a final completion marker and validate outputs, especially when the
remote path does not propagate nonzero exit status correctly.

## Unix command-line baseline

Audit the basic CLI list in the Unix bootstrap separately from language runtimes.
In addition to the GNU tools and existing shell dependencies, install the
applicable portable tools:

```zsh
brew install mosh tmate git-delta eza ugrep less aria2 htop bandwhich \
  fribidi pv progress ncdu tealdeer tag wireguard-tools gnupg sox sdcv rm-improved
```

Check current formula metadata before installing old entries. A missing formula
must be recorded explicitly; `hping` is no longer available under that name in
Homebrew. `tmate` remains installable but is marked deprecated, so retain it
only where that workflow is needed. Installing a networking CLI does not require
enabling a server or changing the machine's network configuration.

Homebrew's `util-linux` is keg-only. Expose just its `flock` in the user's bin
directory if needed, and test mutual exclusion with a temporary lock file.
Avoid force-linking the whole keg over macOS utilities.

The active URL helpers also use the Nim programs from `setup/setup_misc`:
install Nim and build `htmlmetadata` and `unalix` with Nimble, then test their
entry points. Unalix can fail to build with Nim 2.2 because of its older
sequence/tuple assumptions. Use a compatible compiler or transfer a working
native binary after checking its libraries and checksum. Dereference Nimble
launcher symlinks when transferring just an executable. Verify URL cleaning
on an inert fixture before treating it as installed. Audit Dart, Julia, Lisp and
other specialist runtime installs against the intended workflows; keep them explicitly optional when no required
command depends on them. A current Homebrew Ruby does not require running the
old RVM/Rails installer too.

## Full workstation CLI profile

The baseline above is not enough for daily use: media, OCR, document and macOS
control commands (`nightlight`, `brightness`, `blueutil`, `tesseract`,
`ocrmypdf`, `mpv`, ...) are called from shortcuts and helpers and fail only when
used. `setup/macOS/workstation-tools.json` is the profile: the formulae to
install, and the command names that must resolve afterwards, grouped by use.
`setup/macOS/workstation-tools.py` audits it, and with `--apply` installs what
is missing, including Kitty's ALM Fixed font. It writes one log per formula
and an `audit.json` under `~/.local/state/mac-bootstrap/`:

```zsh
~/scripts/setup/macOS/workstation-tools.py           #: audit only
~/scripts/setup/macOS/workstation-tools.py --apply   #: install, then audit
```

It exits non-zero while any required formula, command or font is missing.
GUI apps and provider logins have separate setup steps. The profile's
`native_helpers` contains recipes for `pbv`, `input_lang_get_objc` and the
legacy `xml2` family. The command audit reports them until they are built.

Three traps it handles, all seen on a fresh Mac:

- The shared `.gitconfig` rewrites `https://github.com/` to SSH. Before the new
  machine's key is registered on GitHub, and before it knows GitHub's host keys,
  every `brew tap` fails with "Host key verification failed". Homebrew strips
  `GIT_CONFIG_GLOBAL` from git's environment, so it cannot be switched off from
  outside. The helper therefore clones public taps itself over HTTPS with the
  global config disabled, and appends GitHub's published host keys (from
  `https://api.github.com/meta`) to `~/.ssh/known_hosts`. `brew update` on those
  taps still goes over SSH, so it works only after the key is registered.
- `nightlight` comes from the `smudge/smudge` tap and builds from source; it
  pulls in Homebrew's `rust` as a build dependency next to rustup. rustup's
  `~/.cargo/bin` stays first on `PATH`, as on the source Mac.
- `brightness` must be built `--HEAD` for Apple Silicon built-in panels.

Formulae left out deliberately: `gerbil-scheme` (conflicts with ghostscript over
`gsc`, and nothing calls it), `chezscheme` (unused), and `sshfs` (Linux-only in
Homebrew core; macOS needs macFUSE).

After installing, check behaviour, not just presence, on synthetic inputs: OCR a
rendered text image with `tesseract` and `ocrmypdf`, then read it back with
`pdftotext`; encode a tone and a short video with `ffmpeg` and inspect them with
`ffprobe`/`mediainfo`; play the tone with `mpv --ao=null`. For macOS controls,
only read status (`nightlight status`, `brightness -l`, `SwitchAudioSource -c`,
`displayplacer list`); toggling them changes the owner's display. `blueutil`
needs a Bluetooth privacy approval that macOS asks for in the GUI session. Over
SSH it hangs, without an error, until someone approves the prompt on the Mac's
screen; after that it works over SSH too.

Tesseract cannot read images through a symlinked directory such as `/tmp`
([tesseract#4333](https://github.com/tesseract-ocr/tesseract/issues/4333)),
which makes `ocrmypdf` fail in SSH sessions, where `TMPDIR` is unset and Python
falls back to `/tmp`. `~/.shared.sh` sets `TMPDIR` from
`getconf DARWIN_USER_TEMP_DIR` when it is missing.

## Services and login startup

Redis must run before a full shell load. Use a user LaunchAgent, loopback bind,
protected mode, and the password from `~/.redis-auth` (mode 600). Keep its config,
data and log paths under the user's Library. Verify authenticated `PING` and
rejection of an unauthenticated request before enabling startup. Never print the
password in diagnostics. Keep the service independent of shell initialization.

The launcher sources `~/.startup..private..zsh` once, after the shared services.
Keep only private services and settings there, such as proxy configurations.
The private notes repository keeps a version of it per workstation, at
`~/notes/private/configs/<host>/.startup..private..zsh` (mb2's host directory is
`mb2.local/evar`). Whether the live file is a symlink to that version or a separate
copy depends on the workstation; on mb2 and scion it is a symlink. Check with
`ls -l ~/.startup..private..zsh` before editing: where it is a copy, a line added
only to the notes version never runs at login (mb2's disk page stayed down after a
reboot this way). Keep the file owner-only (mode 600, or 700 if executable): it can
hold credentials.

Paseo Desktop manages its bundled daemon by default. For a standalone daemon,
first install a CLI version matching Desktop into an independent npm prefix:

```zsh
npm install --global --prefix "$HOME/.local/share/paseo-cli" @getpaseo/cli@VERSION
"$HOME/.local/share/paseo-cli/bin/paseo" --version
```

Use the version reported by the affected Desktop/daemon, rather than upgrading
one side silently. This avoids altering a shared pnpm store. Check that `paseo`
resolves to this independent installation, not Desktop's bundled launcher.
Before takeover, confirm there are no active agents, back up Desktop settings,
and quit Desktop. Set `settings.daemon.manageBuiltInDaemon` in Desktop's settings
file to false, keeping
all other settings, then start the standalone CLI with the existing `PASEO_HOME`.
Preserve its config, server identity and pairing files. Start it after login
initialization with the account's shell explicitly selected (`SHELL=/bin/zsh`),
since helper initialization can change the inherited `SHELL`. The launcher
runs `paseo daemon start` on every Mac; the supervisor backgrounds itself.

Verify `paseo daemon status --json` reports `desktopManaged: false`, a reachable
daemon and the same server identity. Reopen and quit Desktop once and confirm
the standalone supervisor stays alive. Repeat `paseo daemon start` and verify
it reuses that supervisor. Test boot recovery separately after FileVault unlock.
Do not run both supervisors for the same home.

Install provider CLIs in the destination account and run
`paseo provider diagnostic claude --json` (also `codex` and `antigravity`) against
the actual daemon. A binary or provider marked available does not prove an
account is signed in. Use fresh provider login flows unless credential migration
has been explicitly approved; do not copy an entire agent home to install a CLI.
See [Paseo's server install](https://paseo.sh/docs.md) and
[daemon lifecycle](https://paseo.sh/docs/cli.md).

After installing the binaries, connect their portable configuration too. Back up
existing files, then link both Claude seats' `settings.json` to
`configFiles/claude-code/settings.json`, Codex's `~/.codex/hooks.json` to
`configFiles/codex/hooks.json`, and Antigravity's `~/.gemini/config/hooks.json`
to `configFiles/antigravity/hooks.json`. Link the personal/work Claude themes
using [agfi:claude-themes-link]. Preserve installer-only Claude preferences,
such as its update channel, in that seat's `settings.local.json`.

Select portable Codex and Antigravity preferences explicitly: model/reasoning,
editor, appearance, status line and notification command. Adapt paths and leave
account credentials, project trust, hook approvals, MCP credentials and plugin
installation state on their own host. Installing hook definitions does not
establish that the provider trusts or has executed them. After owner sign-in,
review the hooks through the provider's normal interface.

The shared Claude settings name `/usr/local/libexec/night-askpass` as
`SUDO_ASKPASS`; see [Sudo dialogs](#sudo-dialogs).
The shared settings declare the official
`anthropics/claude-plugins-official` marketplace so new hosts discover the same
plugin catalog. Install the enabled official clangd plugin
with `claude plugin install clangd-lsp --marketplace
anthropics/claude-plugins-official --json`, and check the installed payload plus
the `clangd` executable separately from account login. Keep the tracked settings
link intact if an installer replaces it.

Startup runs from Kitty: its ivy tab calls the launcher. Do not add a login
LaunchAgent for it, because a tmux server started by launchd has none of Kitty's
privacy grants (see below). Scheduled maintenance ([agfi:chronic-all]) runs only
on hosts the launcher does not exclude.

We run [DroppedSpoon](https://github.com/NightMachinery/droppedspoon), our fork
of the unmaintained Hammerspoon v1, instead of the Homebrew cask; its README
covers building, signing and switching. It uses the same configuration and `hs`
command, so everything here about Hammerspoon applies to it.

A second Mac needs neither Xcode nor a signing certificate. Copy the installed,
already signed app from a Mac that has it, and switch at the new Mac's screen:

```sh
ditto -c -k --keepParent /Applications/DroppedSpoon.app DroppedSpoon.zip  # on the first Mac
ditto -x -k DroppedSpoon.zip /Applications                                # on the second
codesign --verify --deep --strict /Applications/DroppedSpoon.app
scripts/droppedspoon.zsh switch                                           # from the fork's checkout
```

macOS ties the permissions to the certificate that signed the app, so update the
second Mac by copying again. An `install` there signs with another certificate,
and the permissions have to be granted once more. `switch` only redirects an
`hs` link that points to Hammerspoon; on a Mac that never had Hammerspoon, link
`/Applications/DroppedSpoon.app/Contents/Frameworks/hs/hs` into the `PATH`.

Then turn DroppedSpoon on under Privacy & Security > Accessibility, reload the
configuration, and check that input can really be intercepted:

```sh
hs -c 'local t = hs.eventtap.new({hs.eventtap.event.types.flagsChanged}, function() return false end); t:start(); local ok = t:isEnabled(); t:stop(); return ok'
```

`hs.accessibilityState()` is not enough: in a process that was running when
macOS withdrew the permission it still says `true`, while every new event tap
fails with "Unable to create eventtap" and hyper works only now and then.

Hammerspoon's config needs Lua 5.4 rocks `penlight`, `luaposix`,
`lrexlib-PCRE2` and `redis-lua` (which installs LuaSocket). Use the per-user
rock tree and the matching Lua version. Link
`~/.hammerspoon/init.lua` to `../scripts/hammerspoon/boot.lua`. Accessibility,
Automation and input permissions are granted separately through macOS.
After reloading, check that both `hyper_modality` and `hyper_toggler_1` exist
and that `hammerspoonReloadHeldBy` is defined at the end of the configuration.
The IPC channel can work even when an earlier missing module stopped startup.
Finish with a physical Fn plus Hyper shortcut test; a successful HID map
readback alone does not verify the shortcut.

After cloning vcsh, audit tracked symlinks for paths into the source user's
home. Back up conflicting files before checkout. Fetch updates from the same
GitHub repository used by the source machine, even if the transport is HTTPS
until the new host has its own GitHub authentication.

Kitty's configuration uses Fira Code and Victor Mono, plus helper commands in
`/usr/local/bin`. Doom additionally requires Fira Mono and Symbols Nerd Font Mono;
Fira Code does not provide the Fira Mono family. Install those fonts, link `bicon_zsh.dash`, `ffscrollback.sh`,
`emacs_scrollback.sh` and `wait4user.sh` from `zshlang/wrappers`, and expose the
Homebrew Zsh as `/usr/local/bin/zsh`. The terminal wrapper uses `/bin/sh` because
macOS has no `/bin/dash`. Compile Kitty's bundled `kitty.terminfo` into
`~/.terminfo`, and verify `TERM=xterm-kitty infocmp` and an interactive login
shell. Recheck the symlink targets before launching the GUI.

Kitty uses ALM Fixed for Persian text. The workstation installer downloads the
TrueType release, verifies its SHA-256 and installs it in `~/Library/Fonts`
if the font is missing. [ALM Fixed on CTAN](https://ctan.org/pkg/almfixed)

Copy the other configured font files directly into `~/Library/Fonts`, preserving
changed destination files in a small backup. The current selection includes
Fira Code, Fira Mono, Victor Mono, Symbols Nerd Font Mono and the legacy
all-the-icons families. Copy actual font files rather than another account's
absolute symlinks. A file in that directory is not proof it is registered.
Build `setup/macOS/register-fonts.m` with Foundation and CoreText, then run it
as the graphical user with the font paths. It registers at user scope and
accepts an already-registered font; JSON output reports failures per file.
When installing over SSH, run registration as a one-shot LaunchAgent in the
`gui/<uid>` domain and remove that job afterward.

A missing `Fira Mono` can interrupt Doom's `after-init-hook` before theme
loading and finalization, so both the theme and Space leader can be absent
while `night-loaded` is true. Treat that marker as configuration evaluation,
not completed UI startup. After installing the font, repair an affected live
instance with `doom-init-fonts-h`, `doom-init-theme-h` and, only when
`doom-init-time` is nil, `doom-finalize`. This preserves buffers. Verify full
startup and the intended interaction only within the owner's testing scope.

Kitty also needs `~/.kitty_custom_1.conf` linked to
`~/scripts/configFiles/kitty/me.conf`. That include selects `session.kitty`,
with the ivy workspace and terminal Emacs among the tabs, and exports the
terminal background hints. Without it, Kitty starts a plain shell. Session
changes require a full Kitty restart, which can terminate direct child jobs;
coordinate that restart rather than closing a user's terminal to test it.
The first tab runs plain [agfi:ivy]. When no `ivy` tmux session exists, it runs
the full startup (the launcher, then the workspace), even if background jobs
already started a tmux server. When the session exists, it offers to reattach
instead. Do not point the tab at [agfi:ivy-self]: that builds only the
workspace and skips the launcher, which is how every boot from 2026-10-26 to
2026-11-18 came up without BrishGarden, Caddy, the lock watcher and the rest.

A tmux server keeps the macOS privacy grants of whatever started it, and every
later session shares them. Started by Kitty's ivy tab, it inherits Kitty's Full
Disk Access. Started by a LaunchAgent, it has none, so `omni-history` gets
"Operation not permitted" on Brave's history and serves nothing. Grant Kitty
Full Disk Access in System Settings.

The workstation include removes inherited `SSH_CLIENT`, `SSH_CONNECTION`,
`SSH_TTY`, `PROMPT_PURE_SSH_CONNECTION` and `amSSH` from local Kitty children.
An app opened through SSH can inherit these markers, causing Pure to show
`user@host` in a local tab despite the prompt's stale-utmpx guard. Actual
SSH/mosh sessions establish their own remote context. When bootstrapping an
already-running tmux server over SSH, clear stale global transport markers
there too before creating local sessions; preserve existing session state.

Audit the complete link setup rather than assuming a dotfiles checkout creates
its untracked links. `python3 setup/macOS/link-workstation.py` prints the current
state; add `--apply` to back up conflicts and install user links. Run its separate
`--system --home /path/to/user --apply` phase with privileges for `/usr/local`
wrappers. The helper covers the relevant `setup/setup_links` files without
running its old install steps, creating dangling legacy binaries or depending
on an account-name test. It preserves an existing Kitty theme selection.
Tracked links inside the repository must also be relative, including Zopen's
launcher resource. A relative link to an optional generated compilation database
can remain unresolved until that project is built; do not point it at another
user's build directory.

In particular, link `~/.gitconfig` to `symlinkme/local/.gitconfig`, copy the
owner's `~/.gitignore_global`, and install `git-lfs` for the required Git filter.
Compare source and destination newline settings before calling copied notes
modified: `core.autocrlf=input` and `core.eol=lf` can remove CRLF-only status
noise without changing the files. Keep credentials and signing keys separate;
a config link does not authenticate GitHub or supply its signing key. The MPV
config link needs its own repository at `~/code/lua/mpv`; do not create it when
that directory is absent.

Generate agent instructions with [agfi:agents-md-sync] and install the available
skill links with [agfi:agent-skills-link]. Keep generated global instruction
files managed by those helpers. Provider sign-ins and private skill/config
repositories remain separate, deliberate migration steps.

## Workflow postflight

For native preference checks, use System Settings’ `View > Menu Bar` menu.
It can reach the pane when a Settings deep link opens General or leaves a stale
search visible. Read the pane’s controls after dialogs close, including menu
visibility, Always/When Active choices and Battery percentage. Control Center
placement is a separate check on macOS versions with the Control Gallery.

Store-backed Brave extension payloads still need native activation. Open
`brave://extensions/`, switch each requested extension on and handle any
`Action Required` menu entry with `Enable Extension`. Scroll lower cards into
view before clicking. Verify that every card says `On` after activation;
payload presence or a successful automation call does not prove enablement.
Install Brave-maintained uBlock Origin through
`brave://settings/extensions/v2` and accept its native `Add extension` prompt.

A working Hyper key still needs its tools' data. Install the emoji repository at
`~/code/misc/unicode-emoji-json`, rebuild from the latest stable Unicode release
and run its consistency tests. Reload the picker and test Hyper+A search/copy.
Migrate `~/notes`, `~/base/dicts`, `~/.stardict` and `~/.sdcv_ordering` when required,
preserving symlinks and destination changes. Check actual English, Persian and
German lookups through the shell helpers after checksum verification.

The GUI launcher [agfi:emc-launch-gui] uses the existing emacs-plus installation
when available, then `/Applications/Emacs.app`. `NIGHT_EMACS_APP` can select an
explicit executable. Verify this path without launching a second GUI instance.
An absent Homebrew formula must never turn an empty cellar path into a root
glob: checking automounted directories under `/` can stall a graphical launch.

Emacs.app and Doom are separate installs. Bring over the pinned Doom base and
configuration, initialize loaded submodules, install packages and native modules,
and verify a real daemon plus GUI startup. Wait for the completed Doom startup
and its server restart before evaluating through emacsclient, then require an
artifact written by Emacs itself. An early socket and a zero client status can
precede a dropped request during server restart. For mail follow `~/doom.d/docs/email.md`:
private identity, destination Keychain password, notmuch/isync/msmtp/flock,
LaunchAgent, completed server sync and inbox access. Never use an unsolicited
outgoing test message as validation.

Install AltTab and Maccy, copy the patched Homerow bundle, and migrate their
preference domains after backing up destination settings. Adapt home paths and
verify shortcuts and macOS permissions. Maccy's settings do not require copying
clipboard history.

Private startup can run [agfi:v2-on], private `xray-run` proxy sessions,
[agfi:clipboard-remote-listen] and the html-reports `ctl-mem` loop. Install xray,
gost and the Python/Go helpers before enabling them. The launcher starts
[agfi:clipboard-record] on every Mac; it keeps the clipboard history that `cl` reads. Check live tmux panes,
loopback listeners and repeat startup without duplicate services. Keep proxy
URLs outside this public repository.

Deploy the memory panel with its own device config and owner-only access,
private Unix sockets, Caddy and Tailscale Serve. Check both its HTTPS page and
health endpoint. Set launchd's PATH explicitly to the Python environment with
PyYAML and TOML support; a successful interactive build does not verify launchd.
Use the public-network pf installer with explicit `--tailscale --ipv6`, verify
its active rules and persistence, then test Mosh through both pf and the macOS
application firewall. See [tailscale-setup.md](tailscale-setup.md).


## App data and keyboard postflight

Install the requested desktop apps explicitly, including DeltaChat, NordVPN,
Throne, Skim and Thunderbird when those workflows are needed. Homebrew can
continue other casks after a package installer fails, so verify every bundle.
For a privileged package use the required `sudo -kA /usr/sbin/installer` path
and verify its signed app; do not infer success from a remote exit status.

Thunderbird profile and credential migration requires explicit owner approval
for each destination. With Thunderbird closed on both Macs, copy
`~/Library/Thunderbird/` directly, excluding process locks and backing up target
files privately. Check file hashes, configured profile paths, `key4.db`,
`cert9.db` and `logins.json`; keep the encryption database and encrypted logins
together. Adapt old absolute home paths. A Primary Password may still need to be
entered locally. Do not send test mail or open a nonempty Outbox automatically.

Handy's app bundle alone is insufficient: copy its settings store from
`~/Library/Application Support/com.pais.handy/` and the selected model's actual
cache. Custom GGUF models can live in the Hugging Face cache under
`~/.cache/huggingface/hub/models--OWNER--MODEL/`; preserve both blobs and snapshot
symlinks. Verify the selected file resolves after copying. Settings/models do
not require transferring recordings or transcription history.

On Touch Bar hardware, use `PresentationModeGlobal=functionKeys` in
`com.apple.touchbar.agent` and `com.apple.keyboard.fnState=true` when permanent
F1–F12 is wanted. Back up those keys, restart TouchBarServer and test the physical
row together with the Fn-to-Hyper mapping.

Enable the macOS application firewall and stealth mode alongside the pf filter,
then verify the necessary app-specific allowances, especially Mosh. Do not
select block-all when the intended workstation services need incoming access.
For broken Settings search, reproduce a real typed query and check language,
region and input-source registration before considering a disk-wide index
rebuild. A preference-refresh workaround is an experiment until actual results
appear; restore unsuccessful experiments and retain a precise open issue.

Use direct resumable transfers for ordinary data with targeted destination
backups. Consistency snapshots may be useful for live databases or images;
keep them only through verified acceptance, then remove the owned snapshot.
Retain small manifests and results, rather than permanent payload staging.
