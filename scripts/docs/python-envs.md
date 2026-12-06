# Python environments: libraries in conda, tools in uv

Python lives in two separate places, split by what a package is used for.

- **Libraries** (anything a script or notebook imports) go into one conda env.
  On the Mac that is the `py314` env of a Miniforge install at `~/miniforge3`;
  the bootstrap creates the same kind of env on servers (stage
  [[NIGHTDIR:setup/bootstrap/stages/40-conda.sh]], knobs `NIGHT_PY_ENV` and
  `NIGHT_PY_VERSION`). Its `bin` comes first in `PATH`, so it is the default
  `python`. The manifest is `python/requirements.txt`, installed by
  [agfi:ins-pip].

  Older servers set up by `setup/minimal_proxy` use a micromamba env named
  `p314` instead, activated by a micromamba hook in host-local shell config
  that `~/.shared.sh` does not touch. A service that imports libraries in
  process, such as betterborg, needs them in this env; `launchers/various.zsh`
  keeps betterborg on the previous env until its tests pass on the new one.
- **Tools** (Python programs used as commands: `yq`, `gallery-dl`, `llm`,
  `brishgarden`, ...) each get their own venv through `uv tool install`, with
  their executables in `~/.local/bin`. The manifest is `python/uv-tools.txt`,
  one argument list per line, installed by [agfi:ins-uv-tools]; add one with
  [agfi:uvtadd].

## Why the split

When everything shared one env, a tool's pins fought every library's pins,
and a Python upgrade had to carry all of them at once. One tool could hold
the whole env back: `watchgod` pinned `anyio` below 4, which broke starlette
and streamlit. With isolated venvs a tool can even stay on an older Python
(`uv-tool-install --python 3.12 foo`) without affecting anything else.

Tool venvs use a uv-managed interpreter (`UV_PYTHON_PREFERENCE=only-managed`
in [agfi:uv-tool-install]), never the conda env, so rebuilding or removing
that env cannot break a tool.

## Conventions

- A tool whose plugins must share its venv takes them as `--with`: `llm`'s
  plugins, for example. A separate `uv tool install llm-foo` would create a
  second venv that `llm` never sees.
- Local checkouts are installed editable, with `~/` paths in the manifest
  (expanded by `ins-uv-tools`). A local tool that imports one of our own
  libraries gets it as `--with-editable`, otherwise uv would resolve it from
  PyPI: BrishGarden uses `--with-editable ~/code/python/brish`.
- [agfi:brishgarden-boot] runs the uv tool, `~/.local/bin/brishgarden`,
  whenever it exists, and only otherwise the first `brishgarden` on `PATH`.
  A server may still have an old `brishgarden` in a conda env that other
  services share and that comes first on its `PATH`; upgrading the garden
  inside that env would upgrade their packages too. A host without the local
  checkouts installs the tool from git:
  `uv tool install --python 3.14 'brishgarden @ git+https://github.com/NightMachinery/BrishGarden.git@<rev>'`,
  which takes Brish and PyNight from PyPI. Check which interpreter it got
  (see the end of this file): an old uv can pick a 3.14 release candidate,
  which current pydantic cannot import under.
- [agfi:chronic-update] upgrades the tools through [agfi:uv-tools-upgrade],
  which skips the ones in `uv_tools_upgrade_skip` (BrishGarden by default):
  upgrading a running server's venv swaps files underneath it.
  It runs weekly and takes releases at least seven days old; see
  [install-cooldown.md](install-cooldown.md).
- A tool that Homebrew already ships (`ocrmypdf`, `googler`,
  `speedtest-cli`) stays a brew formula, not a uv tool.
- `pi` ([agfi:pip-install]) installs into the env that owns the `python3`
  on `PATH`, through [agfi:uv-pip]. Its uv installs use `--system-certs` to
  trust the platform certificate store. This replaces uv's deprecated
  `--native-tls` option; the pip fallback and Git-install path receive no
  uv-specific certificate flags.

## Upgrading Python

1. Create a new env for the new version and reinstall the libraries into it.
   Install them one at a time, so a single package without wheels for the new
   Python fails alone instead of aborting the whole batch.
2. Move the tools with `uv python install X.Y` and then
   `uv tool upgrade --all --python X.Y`, then run each tool once. A tool
   that cannot move gets `--python` pinned on its manifest line.
3. Point `PATH` at the new env in `~/.shared.sh`, run `brishz-restart`, and
   smoke-test the tools.

Check which interpreter uv actually used, with `uv python list
--only-installed`: during the 3.14 move it silently picked a stale managed
alpha (3.14.0a5) until a stable 3.14 was installed and the alpha removed.
