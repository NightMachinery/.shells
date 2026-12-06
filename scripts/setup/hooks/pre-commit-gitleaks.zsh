#!/bin/zsh -f
# night-hook: pre-commit-gitleaks
#: Secret scan of the staged changes, run before every commit (git commit and
#: git commit-own alike). setup/hooks/install.zsh copies it into the hooks
#: directory of vcsh night.sh and ~/doom.d.
#:
#: With gitleaks: `gitleaks git --staged', secrets redacted in its output.
#: Without it: a built-in check of the staged diff for high-confidence token
#: shapes, with a warning that the full scan did not run. A finding, or a
#: scanner that fails, blocks the commit; nothing passes silently.
#:
#: False positive: put `gitleaks:allow' in a comment on that line, or add an
#: allowlist to the repo's .gitleaks.toml. To commit anyway, once:
#: `git commit --no-verify' (or `git commit-own --no-verify').
emulate -R zsh
setopt pipefail

function h-pre-commit-gitleaks-bin {
    #: gitleaks from PATH, else from the usual install places (a hook may run
    #: with a thinner PATH than a shell). Sets REPLY.
    local candidate
    REPLY=''
    candidate="$(whence -p gitleaks 2>/dev/null)"
    if [[ -n "${candidate}" ]] ; then
        REPLY="${candidate}"
        return 0
    fi
    for candidate in "${HOME}/.local/bin/gitleaks" /opt/homebrew/bin/gitleaks \
        /usr/local/bin/gitleaks /home/linuxbrew/.linuxbrew/bin/gitleaks ; do
        if [[ -x "${candidate}" ]] ; then
            REPLY="${candidate}"
            return 0
        fi
    done
    return 1
}

function h-pre-commit-gitleaks-builtin {
    #: Prints `file: rule' for each added line that looks like a secret, never
    #: the value itself; exits 1 if any did.
    command git diff --cached --no-ext-diff --no-color --unified=0 --diff-filter=ACMR |
        command perl -ne '
            BEGIN {
                @rules = (
                    [ "github-token",       qr/\bgh[pousr]_[A-Za-z0-9]{36,}/ ],
                    [ "github-pat",         qr/\bgithub_pat_[A-Za-z0-9_]{22,}/ ],
                    [ "anthropic-key",      qr/\bsk-ant-[A-Za-z0-9_-]{20,}/ ],
                    [ "sk-key",             qr/(?<![A-Za-z0-9_-])sk-(?!ant-)(?=[A-Za-z0-9_-]*[0-9])[A-Za-z0-9_-]{20,}/ ],
                    [ "aws-access-key",     qr/\b(?:AKIA|ASIA)[0-9A-Z]{16}\b/ ],
                    [ "slack-token",        qr/\bxox[bap]-[0-9A-Za-z-]{10,}/ ],
                    [ "private-key",        qr/-----BEGIN [A-Z ]*PRIVATE KEY-----/ ],
                    [ "google-api-key",     qr/\bAIza[0-9A-Za-z_-]{35}\b/ ],
                );
            }
            if (m{^\+\+\+ (?:b/)?(.*)$}) { $file = $1; next; }
            next unless /^\+/;
            next if /gitleaks:allow/;
            for my $r (@rules) {
                if ($_ =~ $r->[1]) { print "  $file: $r->[0]\n"; $found = 1; }
            }
            END { exit($found ? 1 : 0); }
        '
}

function h-pre-commit-gitleaks-main {
    local bin rc
    local how_to="To commit anyway: git commit --no-verify (or git commit-own --no-verify). A false positive: add gitleaks:allow on that line, or an allowlist in .gitleaks.toml."

    if h-pre-commit-gitleaks-bin ; then
        bin="${REPLY}"
        "${bin}" git --staged --redact --verbose --no-color --no-banner --log-level warn --exit-code 1 . >&2
        rc=$?
        if (( rc != 0 )) ; then
            print -ru2 -- "pre-commit: gitleaks found a possible secret in the staged changes, or failed (exit ${rc}). ${how_to}"
            return 1
        fi
        return 0
    fi

    print -ru2 -- "pre-commit: gitleaks is not installed, so only a basic built-in check ran (install it: 'Security hardening' in ~/scripts/setup/bootstrap/README.org)."
    local out
    out="$(h-pre-commit-gitleaks-builtin)"
    rc=$?
    if (( rc == 1 )) ; then
        print -ru2 -- "pre-commit: possible secret in the staged changes:"
        print -ru2 -- "${out}"
        print -ru2 -- "pre-commit: ${how_to}"
        return 1
    elif (( rc != 0 )) ; then
        print -ru2 -- "pre-commit: the built-in secret check failed (exit ${rc}). ${how_to}"
        return 1
    fi
    return 0
}

h-pre-commit-gitleaks-main
