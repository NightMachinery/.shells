#!/usr/bin/env python3
"""Show the current Claude Code plan usage (like the in-app ``/usage``).

Reads the Claude Code OAuth token (env, macOS Keychain, or credentials
file) and queries the undocumented ``/api/oauth/usage`` endpoint that
Claude Code itself uses. Responses are cached locally because the
endpoint rate-limits aggressively.
"""

from __future__ import annotations

import argparse
import concurrent.futures
import hashlib
import json
import os
import pwd
import re
import shutil
import subprocess
import sys
import tempfile
import textwrap
import time
import unicodedata
import urllib.error
import urllib.request
from dataclasses import dataclass, field, replace
from datetime import datetime
from pathlib import Path
from typing import Callable

from libs.common_sub_status import (
    DARK_THEME_DEFAULT,
    DARK_THEMES,
    LIGHT_THEME_DEFAULT,
    LIGHT_THEMES,
    Style,
    build_style,
    env_first,
    format_relative,
    format_timestamp,
    format_used_percent,
    get_path,
    nonnegative_int,
    positive_int,
)

USAGE_URL = "https://api.anthropic.com/api/oauth/usage"
OAUTH_BETA = "oauth-2025-04-20"
KEYCHAIN_SERVICE_BASE = "Claude Code-credentials"
KEYCHAIN_ACCOUNT_FALLBACK = "claude-code-user"
#: Claude Code rejects any account name outside this set and falls back.
KEYCHAIN_ACCOUNT_RE = re.compile(r"^[a-zA-Z0-9._-]+$")
#: `security` exit code for errSecItemNotFound. Any *other* nonzero exit is a
#: real problem -- a locked keychain, a denied authorization -- and must not be
#: mistaken for "this profile has no credential".
KEYCHAIN_NOT_FOUND = 44
#: errSecInteractionNotAllowed. NOT a denied prompt -- macOS refused to *show*
#: one, because the process is not attached to the GUI session.
KEYCHAIN_NO_GUI = 36
#: userCanceled: a prompt was shown and dismissed.
KEYCHAIN_USER_CANCELED = 128
#: The environment variable holding a token, and the stem of its per-profile
#: forms. `claude setup-token` mints a long-lived token to put in one.
TOKEN_ENV_BASE = "CLAUDE_CODE_OAUTH_TOKEN"
#: The two ways past a GUI-detached session, named wherever we hit one.
GUI_LESS_HINT = (
    "run the report through `brishz`, whose shells are attached to the GUI "
    "session, or set a per-profile token variable (see "
    "docs/claude_code_usage.md)"
)
CREDENTIALS_FILE = Path(os.path.expanduser("~/.claude/.credentials.json"))
DEFAULT_PROFILE_CONFIG = Path(os.path.expanduser("~/.claude.json"))
CACHE_FILE_NAME = "usage.json"
LOGIN_HINT = "open `claude` (or run `/login` inside it) to refresh the token"
#: How an expired Keychain credential is refreshed without a human: print-mode
#: `/usage` is a built-in, answered locally without a model turn, so it spends
#: no tokens and leaves no conversation behind -- while still performing the
#: OAuth refresh every Claude Code startup does, which is the whole point. The
#: script itself still never touches the refresh token.
RELOGIN_COMMAND = "claude"
RELOGIN_ARGV = ("-p", "/usage")
#: Generous: a cold start has to load the whole bundle before it refreshes.
RELOGIN_TIMEOUT_S = 90.0

WINDOW_LABELS = {
    "five_hour": "5h session",
    "seven_day": "7d (all models)",
    "seven_day_opus": "7d Opus",
    "seven_day_sonnet": "7d Sonnet",
}
WINDOW_ORDER = tuple(WINDOW_LABELS)
#: Where the payload has been seen to carry the cloud-session credit: a prepaid
#: dollar balance with an expiry, for Claude Code sessions in the cloud. The
#: name is internal and arbitrary, so extract_cloud_credit() also finds the
#: entry by its shape.
CLOUD_CREDIT_KEY = "iguana_necktie"

LIMIT_KIND_LABELS = {
    "session": "5h session",
    "weekly_all": "7d (all models)",
}


@dataclass
class ProfileReport:
    profile: Profile
    token_info: "TokenInfo | None" = None
    result: "FetchResult | None" = None
    #: Set only when there is nothing to show at all -- not when a fallback
    #: succeeded, which is a degraded report rather than a failed one.
    error: str | None = None
    warnings: list[str] = field(default_factory=list)
    #: None when no refresh was attempted, else "refreshed" or "failed: why".
    relogin: str | None = None


class UsageError(RuntimeError):
    def __init__(self, message: str, *, http_status: int | None = None) -> None:
        super().__init__(message)
        self.http_status = http_status


@dataclass(frozen=True)
class TokenInfo:
    token: str
    source: str
    expires_at_s: float | None = None
    subscription_type: str | None = None
    #: Set when the credential came from somewhere other than the account we
    #: derived, so the report can say so instead of quietly answering from
    #: whatever else matched.
    warning: str | None = None

    @property
    def expired(self) -> bool | None:
        if self.expires_at_s is None:
            return None
        return self.expires_at_s < time.time()


@dataclass(frozen=True)
class UsageWindow:
    key: str
    label: str
    utilization_pct: float | None
    resets_at_s: float | None
    raw: dict
    severity: str | None = None
    is_active: bool | None = None


@dataclass(frozen=True)
class KeychainRead:
    data: dict | None = None
    #: None when the item simply is not there, which is unremarkable; set for
    #: every other failure, which is worth telling the user about.
    error: str | None = None


@dataclass(frozen=True)
class Profile:
    label: str
    #: The profile's CLAUDE_CONFIG_DIR, or None for the default profile.
    config_dir: str | None = None


@dataclass(frozen=True)
class FetchResult:
    payload: dict
    fetched_at_s: float
    from_cache: bool = False
    stale_reason: str | None = None
    #: "api" (fresh fetch), "api-cache" (our own response cache), or
    #: "config-cache" (the profile's own cachedUsageUtilization).
    source: str = "api"


def keychain_service_for(config_dir: str | None) -> str:
    """The Keychain service name Claude Code itself would use.

    Mirrors the derivation in the Claude Code bundle: the service is
    ``Claude Code-credentials`` plus, for any non-default config dir, ``-`` and
    the first 8 hex digits of sha256 over the NFC-normalized config dir path.
    ``CLAUDE_SECURESTORAGE_CONFIG_DIR`` wins over the config dir when it is set.
    The suffix goes at the *end*, after ``-credentials``.
    """
    secure_dir = os.environ.get("CLAUDE_SECURESTORAGE_CONFIG_DIR")
    if secure_dir is not None:
        hashed = secure_dir
    else:
        hashed = config_dir or ""

    if not hashed:
        return KEYCHAIN_SERVICE_BASE

    digest = hashlib.sha256(
        unicodedata.normalize("NFC", hashed).encode("utf-8")
    ).hexdigest()[:8]
    return f"{KEYCHAIN_SERVICE_BASE}-{digest}"


def describe_accounts(accounts: list[str]) -> str:
    """`account 'evar'`, or `accounts 'evar', 'root'` when several were tried."""
    quoted = ", ".join(repr(name) for name in accounts)
    return f"account {quoted}" if len(accounts) == 1 else f"accounts {quoted}"


def keychain_account_passwd() -> str | None:
    """This process's account name according to the passwd database."""
    try:
        name = pwd.getpwuid(os.getuid()).pw_name
    except (KeyError, OSError):
        return None

    return name if name and KEYCHAIN_ACCOUNT_RE.match(name) else None


def keychain_account_candidates() -> list[str]:
    """The Keychain account names to try, best first.

    Claude Code writes the item under ``$USER``, so that has to stay a
    candidate. What must *not* be the fallback is ``getpass.getuser()``, which
    was used here before: it consults ``LOGNAME`` first, then ``USER``,
    ``LNAME`` and ``USERNAME``, and only then the passwd database. A shell
    carrying a stale ``LOGNAME=root`` while running as uid 501 therefore
    derived the account ``root``, which no item has -- and the failure was
    silent, because the default profile then fell through to the unfiltered
    probe below and answered from an expired orphan credential while the work
    profile, which has no such probe, reported no token at all.

    The passwd entry for our own uid comes first: when the environment and the
    uid disagree, it is the environment that is wrong far more often than the
    uid. ``$USER`` follows it rather than being dropped, because the account is
    whatever Claude Code saw when it wrote the item, not whatever is true now.
    """
    names: list[str] = []
    for name in (keychain_account_passwd(), os.environ.get("USER")):
        if not name or not KEYCHAIN_ACCOUNT_RE.match(name) or name in names:
            continue

        names.append(name)

    return names or [KEYCHAIN_ACCOUNT_FALLBACK]


def keychain_account_default() -> str:
    """The account tried first, and the one reported in `--json`."""
    return keychain_account_candidates()[0]


def profile_config_path(config_dir: str | None) -> Path:
    # The default profile keeps its config at ~/.claude.json -- home root, not
    # inside ~/.claude/, which has no .claude.json at all. A custom config dir
    # keeps it inside that dir.
    if config_dir:
        return Path(os.path.expanduser(config_dir)) / ".claude.json"

    return DEFAULT_PROFILE_CONFIG


def credentials_file_paths(config_dir: str | None) -> list[Path]:
    paths: list[Path] = []
    if config_dir:
        paths.append(Path(os.path.expanduser(config_dir)) / ".credentials.json")
    if CREDENTIALS_FILE not in paths:
        paths.append(CREDENTIALS_FILE)

    return paths


def read_json_file(path: Path) -> dict | None:
    try:
        with path.open(encoding="utf-8") as handle:
            data = json.load(handle)
    except (OSError, json.JSONDecodeError):
        return None

    return data if isinstance(data, dict) else None


def user_keychain_paths() -> list[str]:
    """The user's own keychains, to be named explicitly on the `security` argv.

    In a GUI-detached session the keychain search list collapses to
    ``/Library/Keychains/System.keychain`` alone, so a lookup that relies on
    that list finds nothing and ``security`` exits 44 -- indistinguishable from
    a profile that was never logged in. ``security`` takes trailing
    ``[keychain...]`` arguments and documents that "if no keychains are
    specified to search, the default search list is used", so naming them
    removes the dependency on the session.

    Globbed rather than hardcoded: a renamed login keychain is ordinary, and a
    machine may carry several. The canonical login keychain is forced first all
    the same, so a stale duplicate sitting in a renamed copy cannot win the
    search.
    """
    directory = Path(os.path.expanduser("~/Library/Keychains"))
    try:
        paths = sorted(str(path) for path in directory.glob("*.keychain-db"))
    except OSError:
        return []

    login = str(directory / "login.keychain-db")
    if login in paths:
        paths.remove(login)
        paths.insert(0, login)

    return paths


def read_keychain_item(
    *, service: str, account: str | None, timeout: float
) -> KeychainRead:
    command = ["security", "find-generic-password", "-s", service]
    if account is not None:
        command.extend(["-a", account])
    command.append("-w")
    #: Keychain arguments go last. An empty list is fine and leaves the default
    #: search list in play, which is the right behaviour when the glob is empty.
    command.extend(user_keychain_paths())

    try:
        proc = subprocess.run(
            command,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=timeout,
            check=False,
        )
    except subprocess.TimeoutExpired:
        # Almost always an authorization dialog nobody answered. `security` is
        # not the application that created these items, so the first read of
        # each one can prompt -- and that is per item, so granting access for
        # one profile does nothing for the next.
        return KeychainRead(
            error=(
                f"timed out after {timeout:g}s reading Keychain item {service!r} "
                "(an authorization prompt may be waiting for you)"
            )
        )
    except OSError as exc:
        return KeychainRead(error=f"could not run security: {exc}")

    if proc.returncode == KEYCHAIN_NOT_FOUND:
        return KeychainRead()

    #: `security` exits with the low byte of the OSStatus, which is where these
    #: otherwise baffling numbers come from: errSecItemNotFound is -25300 =
    #: 0xFFFF9D2C, and 0x2C is 44; errSecInteractionNotAllowed is -25308 =
    #: 0xFFFF9D24, and 0x24 is 36; userCanceled is -128, so 128. The same
    #: taxonomy is spelled out for [agfi:wifi-password-get-darwin].
    if proc.returncode == KEYCHAIN_NO_GUI:
        #: Root does not rescue this the way it rescues a wifi password: that
        #: item lives in the System keychain, which root opens with no dialog,
        #: whereas these live in the login keychain.
        return KeychainRead(
            error=(
                f"Keychain item {service!r} needs authorization and macOS would "
                "not show a prompt, because this process is not attached to the "
                f"GUI session (security exit 36); {GUI_LESS_HINT}"
            )
        )

    if proc.returncode == KEYCHAIN_USER_CANCELED:
        return KeychainRead(
            error=(
                f"Keychain authorization for item {service!r} was cancelled "
                "(security exit 128)"
            )
        )

    if proc.returncode != 0:
        # stderr only; stdout would be the secret.
        detail = [line for line in (proc.stderr or "").splitlines() if line.strip()]
        return KeychainRead(
            error=(
                f"Keychain item {service!r} could not be read "
                f"(security exit {proc.returncode})"
                + (f": {detail[-1].strip()}" if detail else "")
            )
        )

    try:
        data = json.loads(proc.stdout.strip())
    except json.JSONDecodeError:
        return KeychainRead(error=f"Keychain item {service!r} does not contain JSON")

    if not isinstance(data, dict):
        return KeychainRead(
            error=f"Keychain item {service!r} does not contain a JSON object"
        )

    return KeychainRead(data=data)


def keychain_token_infos(
    *, service: str, accounts: list[str | None], timeout: float
) -> tuple[list[TokenInfo], list[str]]:
    """Returns the credentials found, and separately anything that went wrong.

    A read that fails for any reason other than "no such item" must not look
    like an absent credential: that turns a locked keychain into a silent
    fallback onto stale data.
    """
    if sys.platform != "darwin":
        return [], []

    infos: list[TokenInfo] = []
    errors: list[str] = []
    seen_tokens: set[str] = set()
    seen_accounts: list[str | None] = []
    for account in accounts:
        if account in seen_accounts:
            continue
        seen_accounts.append(account)

        read = read_keychain_item(service=service, account=account, timeout=timeout)
        if read.error is not None:
            errors.append(read.error)
            continue
        if read.data is None:
            continue

        source = "keychain" if account is None else f"keychain:{account}"
        info = token_info_from_oauth(read.data, source=source)
        if info is None or info.token in seen_tokens:
            continue

        seen_tokens.add(info.token)
        infos.append(info)

    return infos, errors


def best_token_info(infos: list[TokenInfo]) -> TokenInfo | None:
    def freshness(info: TokenInfo) -> tuple[bool, float]:
        return (info.expired is not True, info.expires_at_s or 0.0)

    return max(infos, key=freshness, default=None)


def read_credentials_file(config_dir: str | None = None) -> tuple[dict, Path] | None:
    for path in credentials_file_paths(config_dir):
        data = read_json_file(path)
        if data is not None:
            return data, path

    return None


def token_info_from_oauth(data: dict, *, source: str) -> TokenInfo | None:
    token = get_path(data, ("claudeAiOauth", "accessToken"))
    if not isinstance(token, str) or not token:
        return None

    expires_at_s: float | None = None
    expires_at = get_path(data, ("claudeAiOauth", "expiresAt"))
    if isinstance(expires_at, (int, float)):
        # Stored as epoch milliseconds.
        expires_at_s = float(expires_at) / 1000.0

    subscription = get_path(data, ("claudeAiOauth", "subscriptionType"))
    subscription_type = subscription if isinstance(subscription, str) else None

    return TokenInfo(
        token=token,
        source=source,
        expires_at_s=expires_at_s,
        subscription_type=subscription_type,
    )


def token_env_name(label: str) -> str:
    """The per-profile token variable for a profile label.

    Uppercased with any run of non-alphanumerics collapsed to a single ``_``,
    so ``default`` gives ``CLAUDE_CODE_OAUTH_TOKEN_DEFAULT`` and ``work`` gives
    ``CLAUDE_CODE_OAUTH_TOKEN_WORK``.
    """
    suffix = re.sub(r"[^A-Za-z0-9]+", "_", label).strip("_").upper()

    return f"{TOKEN_ENV_BASE}_{suffix}" if suffix else TOKEN_ENV_BASE


def get_token(
    *,
    timeout: float,
    profile_label: str,
    config_dir: str | None = None,
    keychain_service: str | None = None,
    keychain_account: str | None = None,
    keychain_timeout: float | None = None,
    token_env: str | None = None,
    allow_global_env: bool = True,
) -> TokenInfo:
    #: Per-profile variables come first, and the bare global one is accepted
    #: only for a single-profile report. One token cannot stand for two
    #: accounts: used for both profiles it would report the same account twice
    #: under two different headers, which is worse than reporting nothing.
    env_names: list[str] = []
    if token_env:
        env_names.append(token_env)
    if token_env_name(profile_label) not in env_names:
        env_names.append(token_env_name(profile_label))
    if allow_global_env and TOKEN_ENV_BASE not in env_names:
        env_names.append(TOKEN_ENV_BASE)

    for name in env_names:
        env_token = os.environ.get(name)
        if env_token:
            #: Which variable was used, for the same reason the Keychain
            #: account is reported: a wrong one should be visible by eye.
            return TokenInfo(token=env_token, source=f"env:{name}")

    service = keychain_service or keychain_service_for(config_dir)
    accounts = [keychain_account] if keychain_account else keychain_account_candidates()
    account = accounts[0]

    # The derived (service, account) pair is what current Claude Code writes,
    # so it is authoritative and unambiguous even with several profiles logged
    # in. There is more than one candidate account because the environment can
    # disagree with the uid -- see keychain_account_candidates -- and
    # best_token_info picks the live credential from whatever they find.
    # Older versions stored the *default* profile under other account names
    # ("unknown", or no filter at all), so probe those as a fallback when the
    # account was not pinned. A hashed service name cannot have been written by
    # one of those versions, but it gets the unfiltered read all the same: the
    # hash already pins the service to exactly one profile, so an unfiltered
    # match there cannot be another profile's token, and best_token_info
    # prefers a live credential over an expired one. Withholding it bought
    # nothing and cost the work profile its only fallback -- it was the one
    # seat that reported no token at all when the derived account was wrong.
    # Read with its own budget: this one can block on an authorization dialog,
    # which has nothing to do with how long an HTTP request may take.
    if keychain_timeout is None:
        keychain_timeout = timeout

    infos, errors = keychain_token_infos(
        service=service, accounts=accounts, timeout=keychain_timeout
    )
    if not infos and not errors and keychain_account is None:
        #: "unknown" is a default-profile relic, so it is only worth the extra
        #: `security` call on the service that version could have written.
        legacy = [None, *accounts] if config_dir else [None, *accounts, "unknown"]
        infos, errors = keychain_token_infos(
            service=service, accounts=legacy, timeout=keychain_timeout
        )

    keychain_info = best_token_info(infos)
    if keychain_info is not None:
        expected = f"keychain:{account}"
        if keychain_account is None and keychain_info.source != expected:
            #: The silent version of this is how a stale LOGNAME turned into a
            #: 401 from an orphan credential: the fallback worked well enough
            #: to look like an answer. Naming the account that was absent, and
            #: where it came from, makes the next one a one-line diagnosis.
            origin = (
                "this uid's passwd name"
                if account == keychain_account_passwd()
                else "$USER"
            )
            used = (
                "an unfiltered match"
                if keychain_info.source == "keychain"
                else f"account {keychain_info.source.split(':', 1)[1]!r}"
            )
            keychain_info = replace(
                keychain_info,
                warning=(
                    f"Keychain item {service!r} has no entry for account "
                    f"{account!r} ({origin}); used {used} instead"
                ),
            )

    #: Claude Code keeps its credential in the Keychain or in the profile's
    #: .credentials.json, and refreshes only the copy it is using, so the
    #: other copy can sit expired for days. Neither wins by kind: the live
    #: token with the latest expiry does, the Keychain first among equals.
    #: ~/.claude/.credentials.json is another profile's own file, so for a
    #: profile with its own config dir it stays a last resort.
    file_info = None
    file_creds = read_credentials_file(config_dir)
    if file_creds is not None:
        data, path = file_creds
        own = path == credentials_file_paths(config_dir)[0]
        if own or keychain_info is None:
            file_info = token_info_from_oauth(data, source=f"credentials-file:{path}")

    best = best_token_info([info for info in (keychain_info, file_info) if info is not None])
    if best is not None:
        return best

    if errors:
        # Distinct from "no credential exists": say so, rather than letting a
        # locked keychain masquerade as a profile that was never logged in and
        # silently drop to whatever stale cache is lying around.
        raise UsageError(
            f"could not read the Keychain credential for {describe_accounts(accounts)}: "
            + "; ".join(errors)
        )

    tried = ", ".join(str(path) for path in credentials_file_paths(config_dir))
    raise UsageError(
        f"no OAuth token found (tried {', '.join(env_names)}, "
        f"Keychain item {service!r} {describe_accounts(accounts)}, and {tried}); "
        + LOGIN_HINT
    )


class Relogin:
    """Refreshes an expired Keychain credential by running `claude -p /usage`.

    The script cannot refresh an OAuth token itself -- it never sees the
    refresh token -- but Claude Code does it on every startup, and print-mode
    ``/usage`` is a built-in it answers locally, without a model turn. So one
    such run costs nothing, leaves no conversation, and hands the next request
    a live credential.

    At most one attempt per profile, ever: `run` is a no-op after the first
    call, so the 401 retry in `get_usage` cannot become a loop.
    """

    def __init__(
        self,
        *,
        config_dir: str | None,
        enabled: bool,
        force: bool,
        reread: Callable[[], TokenInfo],
        timeout_s: float = RELOGIN_TIMEOUT_S,
    ) -> None:
        self.config_dir = config_dir
        self.enabled = enabled
        #: Debugging hatch: attempt the refresh even on a live credential.
        self.force = force
        self.timeout_s = timeout_s
        self._reread = reread
        self.attempted = False
        #: None, "refreshed" or "failed: <reason>"; reported as `relogin`.
        self.status: str | None = None
        #: The credential read back after a successful refresh, so the report
        #: names what actually answered rather than the stale one.
        self.token_info: TokenInfo | None = None

    def refresh_if_expired(self, token_info: TokenInfo) -> TokenInfo | None:
        """Called before a fetch: spend the refresh rather than a certain 401."""
        if not self.force and token_info.expired is not True:
            return None

        return self.run(token_info)

    def run(self, token_info: TokenInfo) -> TokenInfo | None:
        if self.attempted:
            return None
        self.attempted = True

        if not self.enabled:
            #: Nothing was tried, so there is nothing to report: LOGIN_HINT
            #: already says what to do by hand.
            return None

        if token_info.source.split(":", 1)[0] != "keychain":
            #: A token from a variable is long-lived and minted by hand, and
            #: one from a `.credentials.json` was chosen because the Keychain
            #: held nothing fresher. In neither case is the Keychain copy the
            #: thing to refresh, so this is skipped silently rather than
            #: reported as a failure.
            return None

        binary = shutil.which(RELOGIN_COMMAND)
        if binary is None:
            self.status = f"failed: {RELOGIN_COMMAND!r} is not on PATH"
            return None

        ok, reason = self._invoke(binary)
        if not ok:
            self.status = f"failed: {reason}"
            return None

        try:
            info = self._reread()
        except UsageError as exc:
            self.status = f"failed: no credential after the refresh ({exc})"
            return None

        if info.expired is True:
            #: The command ran and the credential is still stale, which is a
            #: different problem from the command failing -- say which.
            self.status = "failed: the credential is still expired afterwards"
            return None

        self.status = "refreshed"
        self.token_info = info
        return info

    def _invoke(self, binary: str) -> tuple[bool, str]:
        env = os.environ.copy()
        if self.config_dir:
            env["CLAUDE_CONFIG_DIR"] = self.config_dir
        else:
            #: The default seat is the one that exports nothing at all, so it
            #: is selected by *removing* the variable, exactly as the launcher
            #: does. Inheriting ours would refresh some other profile.
            env.pop("CLAUDE_CONFIG_DIR", None)

        #: Claude Code's SessionStart hooks rename the tmux session they find
        #: themselves in, and this child is not the caller's session -- left in
        #: place, these would rename the caller's session out from under them.
        env.pop("TMUX", None)
        env.pop("TMUX_PANE", None)

        #: A fresh directory: the child then neither picks up the settings of
        #: whatever project we are standing in nor writes anything into it.
        workdir = tempfile.mkdtemp(prefix="claude-code-usage-relogin-")
        command = f"{RELOGIN_COMMAND} {' '.join(RELOGIN_ARGV)}"
        try:
            proc = subprocess.run(
                [binary, *RELOGIN_ARGV],
                cwd=workdir,
                env=env,
                stdin=subprocess.DEVNULL,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
                timeout=self.timeout_s,
                check=False,
            )
        except subprocess.TimeoutExpired:
            return False, f"`{command}` timed out after {self.timeout_s:g}s"
        except OSError as exc:
            return False, f"could not run {RELOGIN_COMMAND!r}: {exc}"
        finally:
            shutil.rmtree(workdir, ignore_errors=True)

        #: Captured rather than shown: the report *is* the output here, and a
        #: second rendering of `/usage` in the middle of it is noise. DEBUGME
        #: is how the rest of this repo asks to see the details anyway.
        if os.environ.get("DEBUGME"):
            for stream, text in (("stdout", proc.stdout), ("stderr", proc.stderr)):
                for line in (text or "").splitlines():
                    print(
                        f"claude_code_usage: relogin {stream}: {line}",
                        file=sys.stderr,
                    )

        if proc.returncode != 0:
            lines = [ln.strip() for ln in (proc.stderr or "").splitlines() if ln.strip()]
            if not lines:
                lines = [
                    ln.strip() for ln in (proc.stdout or "").splitlines() if ln.strip()
                ]
            detail = f": {lines[-1][:200]}" if lines else ""
            return False, f"`{command}` exited {proc.returncode}{detail}"

        return True, ""


def cache_path(cache_dir: str, label: str) -> Path:
    # Keyed by profile: profiles share the endpoint but not the account, so one
    # shared cache file would have them overwrite each other's response.
    return Path(os.path.expanduser(cache_dir)) / label / CACHE_FILE_NAME


def read_cache(path: Path) -> FetchResult | None:
    try:
        with path.open(encoding="utf-8") as handle:
            data = json.load(handle)
    except (OSError, json.JSONDecodeError):
        return None

    if not isinstance(data, dict):
        return None

    fetched_at = data.get("fetched_at")
    payload = data.get("payload")
    if not isinstance(fetched_at, (int, float)) or not isinstance(payload, dict):
        return None

    return FetchResult(
        payload=payload,
        fetched_at_s=float(fetched_at),
        from_cache=True,
        source="api-cache",
    )


def write_cache(path: Path, payload: dict) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    data = {"fetched_at": time.time(), "payload": payload}

    fd, tmp_name = tempfile.mkstemp(dir=path.parent, prefix=".usage-", suffix=".tmp")
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as handle:
            json.dump(data, handle)
        os.replace(tmp_name, path)
    except OSError:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass


def fetch_usage(token: str, *, timeout: float, user_agent: str) -> dict:
    request = urllib.request.Request(
        USAGE_URL,
        headers={
            "Authorization": f"Bearer {token}",
            "anthropic-beta": OAUTH_BETA,
            "Content-Type": "application/json",
            "User-Agent": user_agent,
        },
    )

    try:
        with urllib.request.urlopen(request, timeout=timeout) as response:
            body = response.read().decode("utf-8", errors="replace")
    except urllib.error.HTTPError as exc:
        detail = ""
        try:
            detail = exc.read().decode("utf-8", errors="replace")[:200]
        except OSError:
            pass

        message = f"usage endpoint returned HTTP {exc.code}"
        if exc.code == 401:
            message += f" (token rejected); {LOGIN_HINT}"
        elif exc.code == 429:
            message += (
                " (rate limited; the endpoint recovers slowly -- "
                "rely on the cache and avoid --refresh loops)"
            )
        if detail:
            message += f": {detail}"
        raise UsageError(message, http_status=exc.code) from exc
    except (urllib.error.URLError, TimeoutError, OSError) as exc:
        raise UsageError(f"usage endpoint unreachable: {exc}") from exc

    try:
        payload = json.loads(body)
    except json.JSONDecodeError as exc:
        raise UsageError(f"usage endpoint returned invalid JSON: {body[:200]}") from exc

    if not isinstance(payload, dict):
        raise UsageError(f"usage endpoint returned non-object JSON: {body[:200]}")

    return payload


def get_usage(
    token_info: TokenInfo,
    *,
    cache_file: Path,
    ttl_s: int,
    refresh: bool,
    timeout: float,
    user_agent: str,
    relogin: Relogin | None = None,
) -> FetchResult:
    cached = read_cache(cache_file)

    if not refresh and cached is not None and ttl_s > 0:
        age = time.time() - cached.fetched_at_s
        if age < ttl_s:
            #: Answered without touching the network, so no credential was
            #: used and none needs refreshing. A relogin here would spawn a
            #: `claude` on every cached report.
            return cached

    #: A request is about to go out, so a credential we already know to be
    #: expired is worth refreshing rather than spending the round trip on a
    #: certain 401.
    if relogin is not None:
        refreshed = relogin.refresh_if_expired(token_info)
        if refreshed is not None:
            token_info = refreshed

    while True:
        try:
            payload = fetch_usage(
                token_info.token, timeout=timeout, user_agent=user_agent
            )
        except UsageError as exc:
            #: A 401 on a credential that looked live is the other way a stale
            #: token shows up -- the expiry is only what the item claims. The
            #: runner attempts once per profile and then refuses, so this
            #: retries at most once and cannot loop.
            if exc.http_status == 401 and relogin is not None:
                refreshed = relogin.run(token_info)
                if refreshed is not None:
                    token_info = refreshed
                    continue

            if cached is not None:
                print(
                    f"claude_code_usage: fetch failed ({exc}); showing cached data",
                    file=sys.stderr,
                )
                return FetchResult(
                    payload=cached.payload,
                    fetched_at_s=cached.fetched_at_s,
                    from_cache=True,
                    stale_reason=str(exc),
                    source="api-cache",
                )
            raise

        break

    write_cache(cache_file, payload)
    return FetchResult(payload=payload, fetched_at_s=time.time(), source="api")


def config_cache_result(config_path: Path) -> FetchResult | None:
    """The profile's own usage cache, as written by Claude Code itself.

    Claude Code stores the whole usage payload per profile under
    ``cachedUsageUtilization`` in that profile's ``.claude.json``, in exactly
    the shape the endpoint returns. That makes a credential-free, network-free
    fallback possible for any profile. It is only as fresh as the last Claude
    Code session in that profile, which is why callers annotate its age.
    """
    data = read_json_file(config_path)
    if data is None:
        return None

    cached = data.get("cachedUsageUtilization")
    if not isinstance(cached, dict):
        return None

    payload = cached.get("utilization")
    if not isinstance(payload, dict):
        return None

    fetched_at_ms = cached.get("fetchedAtMs")
    if isinstance(fetched_at_ms, bool) or not isinstance(fetched_at_ms, (int, float)):
        fetched_at_s = 0.0
    else:
        fetched_at_s = float(fetched_at_ms) / 1000.0

    return FetchResult(
        payload=payload,
        fetched_at_s=fetched_at_s,
        from_cache=True,
        source="config-cache",
    )


def gather_report(profile: Profile, *, args: argparse.Namespace) -> ProfileReport:
    """Everything needed to render one profile, with no rendering and no I/O
    on stdout -- so several of these can run at once."""
    report = ProfileReport(profile=profile)
    config_path = profile_config_path(profile.config_dir)

    failure: str | None = None
    #: Kept, so the credential can be read again after a relogin with exactly
    #: the derivation that produced the stale one.
    token_kwargs = dict(
        timeout=args.timeout,
        profile_label=profile.label,
        config_dir=profile.config_dir,
        keychain_service=args.keychain_service,
        keychain_account=args.keychain_account,
        keychain_timeout=args.keychain_timeout,
        token_env=getattr(args, "token_env_map", {}).get(profile.label),
        #: See get_token: the bare global variable cannot serve two
        #: profiles, so --all ignores it and says so.
        allow_global_env=not args.all,
    )
    try:
        report.token_info = get_token(**token_kwargs)
    except UsageError as exc:
        failure = str(exc)

    if report.token_info is not None and report.token_info.warning:
        report.warnings.append(report.token_info.warning)

    if args.all and os.environ.get(TOKEN_ENV_BASE):
        #: Silence here would be the trap: the global variable looks like it is
        #: in use, and a report that quietly ignored it would be indistinguish-
        #: able from one that honoured it.
        report.warnings.append(
            f"{TOKEN_ENV_BASE} is set but ignored for --all; use "
            f"{token_env_name(profile.label)} instead"
        )

    if report.token_info is not None:
        #: One runner per profile, so `--all` can refresh at most one seat's
        #: credential each -- the report as a whole never spawns more than one
        #: `claude` per profile.
        relogin = Relogin(
            config_dir=profile.config_dir,
            enabled=args.relogin,
            force=args.force_relogin,
            reread=lambda: get_token(**token_kwargs),
        )

        try:
            report.result = get_usage(
                report.token_info,
                cache_file=cache_path(args.cache_dir, profile.label),
                ttl_s=args.cache_ttl,
                refresh=args.refresh,
                timeout=args.timeout,
                user_agent=args.user_agent,
                relogin=relogin,
            )
        except UsageError as exc:
            failure = str(exc)

        report.relogin = relogin.status
        if relogin.token_info is not None:
            #: So the report names the credential that actually answered, and
            #: stops warning about an expiry that has just been dealt with.
            report.token_info = relogin.token_info

    if report.result is None:
        # No token at all, or a fetch failure with no response cache to fall
        # back on. Two caches can answer, and the order between them matters:
        # our own response cache holds a real response for *this* account,
        # while the profile's `cachedUsageUtilization` is only whatever the
        # last local Claude Code session happened to record, so it is
        # routinely much older and may not exist at all.
        #
        # `get_usage` already consults the response cache, but only once a
        # token has resolved -- so with no token it was never read, and a
        # GUI-less session fell back to hours-old config data, or failed
        # outright, while a fresh response sat on disk unused.
        #
        # `--cache-ttl` is deliberately not applied here. It governs when to
        # skip the network, and there is no network to skip; an expired real
        # response still beats the config cache.
        fallback = read_cache(cache_path(args.cache_dir, profile.label))
        if fallback is None:
            fallback = config_cache_result(config_path)

        if fallback is None:
            report.error = failure or "no usage data available"
            return report

        report.result = replace(fallback, stale_reason=failure)

    return report


def gather_reports(
    profiles: list[Profile], *, args: argparse.Namespace
) -> list[ProfileReport]:
    if len(profiles) == 1:
        return [gather_report(profiles[0], args=args)]

    # Threads, not processes: every profile is a separate account doing its own
    # network round trip, so this is all I/O wait and the GIL is irrelevant.
    # Results are written by index and never appended, so the report order is
    # the order the profiles were given no matter which one finishes first.
    reports: list[ProfileReport | None] = [None] * len(profiles)
    workers = max(1, min(args.workers, len(profiles)))

    with concurrent.futures.ThreadPoolExecutor(max_workers=workers) as executor:
        future_to_index = {
            executor.submit(gather_report, profile, args=args): index
            for index, profile in enumerate(profiles)
        }

        for future in concurrent.futures.as_completed(future_to_index):
            index = future_to_index[future]
            try:
                reports[index] = future.result()
            except Exception as exc:
                # One profile blowing up must not cost the others their report.
                reports[index] = ProfileReport(
                    profile=profiles[index],
                    error=f"{type(exc).__name__}: {exc}",
                )

    return [report for report in reports if report is not None]


def resolve_token_envs(
    args: argparse.Namespace, profiles: list[Profile]
) -> dict[str, str]:
    """Maps profile label to the token variable named for it on the argv.

    Each ``--token-env`` is either ``NAME=VAR``, naming the profile it belongs
    to, or a bare ``VAR``. The bare form is a convenience for a single-profile
    report and is refused under ``--all``, where it could only mean one token
    standing for every account.
    """
    mapping: dict[str, str] = {}
    for spec in args.token_env or ():
        label, sep, var = spec.partition("=")
        if not sep:
            if len(profiles) != 1:
                raise ValueError(
                    "--token-env wants NAME=VAR when reporting several "
                    f"profiles, got {spec!r}"
                )
            mapping[profiles[0].label] = label
            continue

        if not label or not var:
            raise ValueError(f"--token-env wants NAME=VAR, got {spec!r}")
        mapping[label] = var

    known = {profile.label for profile in profiles}
    unknown = sorted(set(mapping) - known)
    if unknown:
        #: A typo here fails silently otherwise: the profile keeps falling
        #: through to the Keychain and the variable is simply never read.
        raise ValueError(
            f"--token-env names unknown profiles: {', '.join(unknown)} "
            f"(known: {', '.join(sorted(known))})"
        )

    return mapping


def resolve_profiles(args: argparse.Namespace) -> list[Profile]:
    if not args.all:
        return [
            Profile(
                label=args.profile_label or "default",
                config_dir=args.config_dir or None,
            )
        ]

    if not args.profile:
        raise ValueError("--all needs at least one --profile NAME=CONFIG_DIR")

    profiles = []
    for spec in args.profile:
        label, sep, config_dir = spec.partition("=")
        if not sep or not label:
            raise ValueError(f"--profile wants NAME=CONFIG_DIR, got {spec!r}")

        profiles.append(Profile(label=label, config_dir=config_dir or None))

    return profiles


def parse_utilization(value: object) -> float | None:
    if isinstance(value, bool) or not isinstance(value, (int, float)):
        return None

    number = float(value)
    # The endpoint has been observed returning both 0-1 fractions and 0-100
    # percentages. Treat fractional floats as fractions; a true float 1.0%
    # would be misread as 100%, but integer percentages pass through intact.
    if isinstance(value, float) and 0.0 <= number <= 1.0:
        return number * 100.0
    return number


def parse_resets_at(value: object) -> float | None:
    if isinstance(value, bool):
        return None

    if isinstance(value, (int, float)):
        number = float(value)
        if number > 1e12:  # epoch milliseconds
            number /= 1000.0
        return number

    if isinstance(value, str):
        try:
            return datetime.fromisoformat(value.replace("Z", "+00:00")).timestamp()
        except ValueError:
            return None

    return None


def looks_like_window(value: object) -> bool:
    return isinstance(value, dict) and ("utilization" in value or "resets_at" in value)


def window_label(key: str) -> str:
    return WINDOW_LABELS.get(key, key.replace("_", " "))


def build_window(key: str, raw: dict) -> UsageWindow:
    return UsageWindow(
        key=key,
        label=window_label(key),
        utilization_pct=parse_utilization(raw.get("utilization")),
        resets_at_s=parse_resets_at(raw.get("resets_at")),
        raw=raw,
    )


def limit_label(limit: dict) -> str:
    kind = limit.get("kind")
    base = LIMIT_KIND_LABELS.get(kind)
    if base is not None:
        return base

    scope_name = get_path(limit, ("scope", "model", "display_name"))
    group = limit.get("group")
    if group == "weekly":
        return f"7d {scope_name}" if scope_name else "7d (scoped)"

    text = str(kind or group or "limit").replace("_", " ")
    return f"{text} {scope_name}" if scope_name else text


def build_limit_window(limit: dict) -> UsageWindow:
    severity = limit.get("severity")
    is_active = limit.get("is_active")
    return UsageWindow(
        key=str(limit.get("kind") or limit.get("group") or "limit"),
        label=limit_label(limit),
        utilization_pct=parse_utilization(limit.get("percent")),
        resets_at_s=parse_resets_at(limit.get("resets_at")),
        raw=limit,
        severity=severity if isinstance(severity, str) else None,
        is_active=is_active if isinstance(is_active, bool) else None,
    )


def extract_windows(payload: dict) -> list[UsageWindow]:
    # Newer responses carry an authoritative `limits` array (integer
    # percents, severity, model-scoped weekly windows); prefer it.
    limits = payload.get("limits")
    if isinstance(limits, list):
        windows = [
            build_limit_window(limit) for limit in limits if isinstance(limit, dict)
        ]
        if windows:
            return windows

    windows = []
    for key in WINDOW_ORDER:
        value = payload.get(key)
        if looks_like_window(value):
            windows.append(build_window(key, value))

    for key in sorted(payload):
        value = payload.get(key)
        if key in WINDOW_ORDER or key == "extra_usage" or looks_like_credit(value):
            continue
        if looks_like_window(value):
            windows.append(build_window(key, value))

    return windows


def is_number(value: object) -> bool:
    return isinstance(value, (int, float)) and not isinstance(value, bool)


def looks_like_credit(value: object) -> bool:
    # The usage windows carry the same dollar fields, set to null, so only
    # numbers in both mark a credit.
    return (
        isinstance(value, dict)
        and is_number(value.get("limit_dollars"))
        and is_number(value.get("remaining_dollars"))
    )


def extract_cloud_credit(payload: dict, *, now: float | None = None) -> dict | None:
    """The cloud-session credit, normalized; None when the account has none.

    `available` means there is money left and it has not expired: what decides
    whether the everyday reports mention it at all.
    """
    key = CLOUD_CREDIT_KEY
    raw = payload.get(key)
    if not looks_like_credit(raw):
        key, raw = next(
            ((k, v) for k, v in sorted(payload.items()) if looks_like_credit(v)),
            (None, None),
        )
        if raw is None:
            return None

    now = time.time() if now is None else now
    used = raw.get("used_dollars")
    remaining = float(raw["remaining_dollars"])
    expires_at = parse_resets_at(raw.get("resets_at"))
    locked_reason = raw.get("locked_reason")
    return {
        "key": key,
        "limit_dollars": float(raw["limit_dollars"]),
        "used_dollars": float(used) if is_number(used) else None,
        "remaining_dollars": remaining,
        "expires_at": expires_at,
        "expires_at_iso": (
            datetime.fromtimestamp(expires_at).astimezone().isoformat()
            if expires_at is not None
            else None
        ),
        "locked_reason": locked_reason if locked_reason else None,
        "available": remaining > 0 and (expires_at is None or expires_at > now),
    }


def render_cloud_credit(
    style: Style, credit: dict | None, *, always: bool = False
) -> str | None:
    """The one-line summary, or None when there is nothing worth showing.

    With `always`, a spent or expired credit is still described; the everyday
    reports leave it out.
    """
    if credit is None or not (always or credit["available"]):
        return None

    text = (
        f"{style.bold('Cloud credit')}: ${credit['remaining_dollars']:,.2f} "
        f"of ${credit['limit_dollars']:,.2f} left"
    )
    expires_at = credit["expires_at"]
    if expires_at is None:
        text += ", " + style.dim("expiry unknown")
    else:
        verb = "expired" if expires_at <= time.time() else "expires"
        text += (
            f", {verb} {format_relative(expires_at)} "
            f"({format_timestamp(expires_at)})"
        )
    if credit["locked_reason"]:
        text += " " + style.red(f"[locked: {credit['locked_reason']}]")
    return text


def render_cloud_only(style: Style, report: ProfileReport) -> str | None:
    """`--cloud-credit`: the profile's credit line alone, or its error."""
    prefix = f"[{report.profile.label}] " if report.profile.label else ""
    if report.error is not None:
        return prefix + style.red(report.error)

    result = report.result
    assert result is not None
    line = render_cloud_credit(
        style, extract_cloud_credit(result.payload), always=True
    )
    if line is None:
        return None
    if result.stale_reason is not None:
        line += " " + style.yellow(f"[stale: {result.stale_reason}]")
    return prefix + line


def render_window(style: Style, window: UsageWindow) -> str:
    if window.utilization_pct is None:
        used = style.dim("n/a")
    else:
        used = format_used_percent(style, round(window.utilization_pct, 1))

    bits = [f"{style.bold(window.label)}: {used} used"]
    if window.resets_at_s is None:
        bits.append(f"resets {style.dim('n/a')}")
    else:
        bits.append(
            f"resets {format_relative(window.resets_at_s)} "
            f"({format_timestamp(window.resets_at_s)})"
        )
        if window.resets_at_s < time.time():
            # Only reachable with cached data. The percent is no longer
            # meaningful, but do not rewrite it to 0 -- that would fabricate a
            # reading we never took.
            bits.append(style.dim("(rolled over)"))

    if window.severity is not None and window.severity != "normal":
        bits.append(style.red(window.severity))

    return " | ".join(bits)


def render_extra_usage(style: Style, extra: object) -> str | None:
    if not isinstance(extra, dict):
        return None

    if not (
        extra.get("is_enabled")
        or extra.get("used_credits")
        or extra.get("spend_limit_reached")
    ):
        return None

    bits = [
        f"{key}: {value}"
        for key, value in sorted(extra.items())
        if value is not None
    ]
    return f"{style.bold('Extra usage')}: " + ", ".join(bits)


def terminal_width(default: int = 100) -> int:
    """Columns to lay the report out in.

    ``shutil.get_terminal_size`` reads ``$COLUMNS`` first and falls back to the
    ioctl, so a piped or captured run gets ``default`` rather than nothing. The
    floor keeps a very narrow pane from wrapping every word onto its own line.
    """
    try:
        columns = shutil.get_terminal_size(fallback=(default, 24)).columns
    except (OSError, ValueError):
        return default

    return max(columns, 40)


def render_human(style: Style, report: ProfileReport) -> str:
    heading = "Claude Code plan usage"
    if report.profile.label:
        heading += f" [{report.profile.label}]"
    lines = [style.bold(style.cyan(heading))]

    if report.error is not None:
        # Rendered as this profile's own section rather than dumped on stderr,
        # so a multi-profile report still shows which one is missing and why.
        lines.append(style.red(report.error))
        return "\n".join(lines)

    token_info = report.token_info
    result = report.result
    assert result is not None
    warnings = report.warnings

    plan = (token_info.subscription_type if token_info else None) or "unknown"
    token_source = token_info.source if token_info else result.source
    lines.append(f"Plan: {style.magenta(plan)} ({token_source})")

    if token_info is not None and token_info.expired:
        lines.append(
            style.yellow(
                "OAuth token expired "
                f"({format_relative(token_info.expires_at_s)}); {LOGIN_HINT}"
            )
        )

    if report.relogin is not None:
        #: Dim: on the happy path this is bookkeeping, and the failure path
        #: already carries LOGIN_HINT in the line above or in the fetch error.
        lines.append(style.dim(f"Relogin: {report.relogin}"))

    windows = extract_windows(result.payload)
    if windows:
        lines.extend(render_window(style, window) for window in windows)
    else:
        lines.append(style.dim("No usage windows in response."))

    extra_line = render_extra_usage(style, result.payload.get("extra_usage"))
    if extra_line is not None:
        lines.append(extra_line)

    cloud_line = render_cloud_credit(style, extract_cloud_credit(result.payload))
    if cloud_line is not None:
        lines.append(cloud_line)

    lines.extend(style.yellow(warning) for warning in warnings or ())

    fetched = f"Fetched: {format_timestamp(result.fetched_at_s)}"
    #: Tracked alongside, because `fetched` carries escape codes by then and
    #: their length is not what has to fit on the line.
    fetched_plain = fetched
    annotated = False

    if result.source == "config-cache":
        age = (
            format_relative(result.fetched_at_s)
            if result.fetched_at_s > 0
            else "age unknown"
        )
        fetched += " " + style.yellow(f"[local cache: {age}]")
        fetched_plain += f" [local cache: {age}]"
        annotated = True
    elif result.from_cache and result.stale_reason is None:
        fetched += " " + style.dim("(cached)")
        fetched_plain += " (cached)"

    #: Wrapped onto its own lines rather than truncated. The annotation exists
    #: to explain the fallback, and what identifies the credential -- which
    #: Keychain item, which account -- sits at the *end* of the sentence, so a
    #: clip removes precisely the half worth reading. One such clip cost a long
    #: investigation: `Keychain item 'Clau...` hid `account 'root'`, which was
    #: the whole answer.
    continuation: list[str] = []
    if result.stale_reason is not None:
        label = "no live data" if result.source == "config-cache" else "stale cache"
        annotation = f"[{label}: {result.stale_reason}]"
        width = terminal_width()
        if len(fetched_plain) + 1 + len(annotation) <= width:
            fetched += " " + style.red(annotation)
        else:
            continuation = textwrap.wrap(
                annotation,
                width=width,
                initial_indent="  ",
                subsequent_indent="  ",
                break_long_words=False,
                break_on_hyphens=False,
            )
        annotated = True

    lines.append(fetched if annotated else style.dim(fetched))
    lines.extend(style.red(line) for line in continuation)

    return "\n".join(lines)


def build_json(report: ProfileReport, *, keychain: dict | None = None) -> dict:
    # A dict rather than a string, so --all can put several of these in one
    # array: two bare objects in a row are not JSON.
    if report.error is not None:
        return {
            "profile": report.profile.label or None,
            "error": report.error,
            "keychain": keychain,
            "relogin": report.relogin,
        }

    token_info = report.token_info
    result = report.result
    assert result is not None
    warnings = report.warnings
    profile = report.profile.label

    windows = [
        {
            "key": window.key,
            "label": window.label,
            "utilization_percent": window.utilization_pct,
            "resets_at": window.resets_at_s,
            "resets_at_iso": (
                datetime.fromtimestamp(window.resets_at_s).astimezone().isoformat()
                if window.resets_at_s is not None
                else None
            ),
            "severity": window.severity,
            "is_active": window.is_active,
        }
        for window in extract_windows(result.payload)
    ]

    return {
        "profile": profile or None,
        "error": None,
        "source": result.source,
        "keychain": keychain,
        "warnings": list(warnings or ()),
        "plan": token_info.subscription_type if token_info else None,
        "token_source": token_info.source if token_info else None,
        "token_expired": token_info.expired if token_info else None,
        "relogin": report.relogin,
        "windows": windows,
        "extra_usage": result.payload.get("extra_usage"),
        "cloud_credit": extract_cloud_credit(result.payload),
        "cache": {
            "from_cache": result.from_cache,
            "stale_reason": result.stale_reason,
            "fetched_at": result.fetched_at_s,
        },
        "raw": result.payload,
    }


def parse_timeout_default() -> float:
    raw = env_first(
        "claude_code_usage_timeout_s", "CLAUDE_CODE_USAGE_TIMEOUT_S", default="10"
    )
    assert raw is not None

    try:
        return float(raw)
    except ValueError:
        return 10.0


def parse_cache_ttl_default() -> int:
    raw = env_first(
        "claude_code_usage_cache_ttl_s", "CLAUDE_CODE_USAGE_CACHE_TTL_S", default="300"
    )
    assert raw is not None

    try:
        value = int(raw)
    except ValueError:
        return 300

    return max(0, value)


def parse_args(argv: list[str] | None = None) -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description="Show Claude Code plan usage (like the in-app /usage)."
    )
    parser.add_argument(
        "--json",
        action=argparse.BooleanOptionalAction,
        default=False,
        help="Output JSON instead of human-readable text (default: %(default)s).",
    )
    parser.add_argument(
        "--cloud-credit",
        action=argparse.BooleanOptionalAction,
        default=False,
        help=(
            "Text output: only each profile's cloud-session credit line, "
            "spent or expired ones included; profiles without one print "
            "nothing (default: %(default)s)."
        ),
    )
    parser.add_argument(
        "--timeout",
        type=float,
        default=parse_timeout_default(),
        help="Timeout in seconds (default: %(default)s).",
    )
    parser.add_argument(
        "--cache-ttl",
        type=nonnegative_int,
        default=parse_cache_ttl_default(),
        help=(
            "Reuse cached responses younger than this many seconds; "
            "0 always refetches (default: %(default)s)."
        ),
    )
    parser.add_argument(
        "--refresh",
        action=argparse.BooleanOptionalAction,
        default=False,
        help=(
            "Skip the cache and fetch fresh data; the cache is still "
            "updated afterwards (default: %(default)s)."
        ),
    )
    parser.add_argument(
        "--relogin",
        action=argparse.BooleanOptionalAction,
        default=True,
        help=(
            "When the Keychain credential is expired or the endpoint answers "
            "401, run `claude -p /usage` once for that profile -- a built-in "
            "that costs no tokens -- to refresh it, then retry once "
            "(default: %(default)s)."
        ),
    )
    parser.add_argument(
        "--force-relogin",
        action=argparse.BooleanOptionalAction,
        default=False,
        help=(
            "Debugging aid: run the relogin even on a live credential. "
            "Implies --refresh, since a cached report makes no request and "
            "would skip the refresh entirely (default: %(default)s)."
        ),
    )
    parser.add_argument(
        "--cache-dir",
        default=env_first(
            "claude_code_usage_cache_dir",
            "CLAUDE_CODE_USAGE_CACHE_DIR",
            default="~/tmp/.claude-usage",
        ),
        help="Directory for the response cache (default: %(default)s).",
    )
    parser.add_argument(
        "--user-agent",
        default=env_first(
            "claude_code_usage_user_agent",
            "CLAUDE_CODE_USAGE_USER_AGENT",
            default="claude-code/2.1.220",
        ),
        help=(
            "User-Agent header; without a claude-code one the endpoint "
            "rate-limits hard (default: %(default)s)."
        ),
    )
    parser.add_argument(
        "--config-dir",
        default=env_first(
            "claude_code_usage_config_dir",
            "CLAUDE_CODE_USAGE_CONFIG_DIR",
            default="",
        ),
        help=(
            "The profile's CLAUDE_CONFIG_DIR. Empty means the default profile: "
            "config at ~/.claude.json and a Keychain service with no hash "
            "suffix. Deliberately NOT defaulted from CLAUDE_CONFIG_DIR itself, "
            "so running inside a Claude Code session cannot silently switch "
            "which profile is reported (default: %(default)r)."
        ),
    )
    parser.add_argument(
        "--all",
        action=argparse.BooleanOptionalAction,
        default=False,
        help=(
            "Report every profile given with --profile, fetched concurrently "
            "and printed in the order given (default: %(default)s)."
        ),
    )
    parser.add_argument(
        "--profile",
        action="append",
        default=[],
        metavar="NAME=CONFIG_DIR",
        help=(
            "A profile for --all, as NAME=CONFIG_DIR; an empty CONFIG_DIR "
            "means the default profile. Repeatable."
        ),
    )
    parser.add_argument(
        "--token-env",
        action="append",
        default=[],
        metavar="NAME=VAR",
        help=(
            "Read a profile's OAuth token from environment variable VAR, as "
            "NAME=VAR; a bare VAR is allowed when reporting a single profile. "
            f"Defaults to {TOKEN_ENV_BASE}_<PROFILE>. Repeatable."
        ),
    )
    parser.add_argument(
        "--workers",
        type=positive_int,
        default=8,
        help="Maximum concurrent profile fetches for --all (default: %(default)s).",
    )
    parser.add_argument(
        "--profile-label",
        default=env_first(
            "claude_code_usage_profile_label",
            "CLAUDE_CODE_USAGE_PROFILE_LABEL",
            default="",
        ),
        help="Profile name shown in the header (default: %(default)r).",
    )
    parser.add_argument(
        "--keychain-timeout",
        type=float,
        default=env_first(
            "claude_code_usage_keychain_timeout_s",
            "CLAUDE_CODE_USAGE_KEYCHAIN_TIMEOUT_S",
            default="30",
        ),
        help=(
            "Seconds to wait for a Keychain read. Separate from --timeout "
            "because the first read of each item can put up an authorization "
            "prompt that a human has to answer (default: %(default)s)."
        ),
    )
    parser.add_argument(
        "--keychain-service",
        default=None,
        help=(
            "Override the derived Keychain service name. Only needed if a "
            "Claude Code build changes the derivation (default: derived from "
            "--config-dir)."
        ),
    )
    parser.add_argument(
        "--keychain-account",
        default=None,
        help=(
            "Override the derived Keychain account name; also disables the "
            "legacy account probe (default: this uid's passwd name, then "
            "$USER)."
        ),
    )
    parser.add_argument(
        "--color",
        choices=("auto", "always", "never"),
        default="auto",
        help="Color mode for human-readable output (default: %(default)s).",
    )
    parser.add_argument(
        "--true-color",
        choices=("on", "off", "auto"),
        default="auto",
        help="True-color mode for human-readable output (default: %(default)s).",
    )
    parser.add_argument(
        "--dark-mode",
        choices=("on", "off", "auto"),
        default="auto",
        help="Theme brightness mode for human-readable output (default: %(default)s).",
    )
    parser.add_argument(
        "--dark-theme",
        choices=tuple(DARK_THEMES),
        default=DARK_THEME_DEFAULT,
        help="Dark true-color theme name (default: %(default)s).",
    )
    parser.add_argument(
        "--light-theme",
        choices=tuple(LIGHT_THEMES),
        default=LIGHT_THEME_DEFAULT,
        help="Light true-color theme name (default: %(default)s).",
    )

    args = parser.parse_args(argv)

    if args.force_relogin:
        #: The relogin rides on the network path, so with a warm cache the
        #: debugging flag would otherwise silently do nothing.
        args.refresh = True

    return args


def main(argv: list[str] | None = None) -> int:
    args = parse_args(argv)
    style = build_style(args)

    try:
        profiles = resolve_profiles(args)
        #: Resolved once, up front: it validates, and a ValueError raised
        #: inside a worker thread would be reported as one profile's failure
        #: rather than as the argv mistake it is.
        args.token_env_map = resolve_token_envs(args, profiles)
    except ValueError as exc:
        print(f"claude_code_usage: {exc}", file=sys.stderr)
        return 2

    reports = gather_reports(profiles, args=args)

    def keychain_of(report: ProfileReport) -> dict:
        # No usable cross-check exists that a token belongs to this profile:
        # the payload carries no account id, the tokens are opaque, and
        # resets_at is recomputed per response (so it is not a fingerprint) and
        # re-anchors on each new session. Report the item that was actually
        # used and let a human judge, instead of emitting a guess that cries
        # wolf on a correct setup.
        return {
            "service": args.keychain_service
            or keychain_service_for(report.profile.config_dir),
            "account": args.keychain_account or keychain_account_default(),
        }

    if args.json:
        objects = [build_json(report, keychain=keychain_of(report)) for report in reports]
        # An array only for --all: a single report stays a bare object, which is
        # what every existing caller parses.
        print(json.dumps(objects if args.all else objects[0], indent=2))
    elif args.cloud_credit:
        lines = [line for report in reports if (line := render_cloud_only(style, report))]
        print("\n".join(lines) if lines else style.dim("No cloud credit."))
    else:
        print("\n\n".join(render_human(style, report) for report in reports))

    return 1 if any(report.error is not None for report in reports) else 0


if __name__ == "__main__":
    raise SystemExit(main())
