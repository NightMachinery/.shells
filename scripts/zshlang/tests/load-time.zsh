#!/usr/bin/env zsh
# Starting a shell must print nothing, even where an agent's sandbox refuses
# temp files or the network. PE/Zsh.org, "Code outside functions runs on
# every shell start", says why. Run with: zsh -f zshlang/tests/load-time.zsh

emulate -R zsh
setopt errexit pipefail typesetsilent

typeset -gi load_time_test_failed=0

function load-time-test-check {
    #: Runs the shell start in $2..; any output or a nonzero exit fails it.
    local label="$1" out rc=0
    shift
    out="$("$@" 2>&1)" || rc=$?
    if (( rc != 0 )) || [[ -n "${out}" ]] ; then
        print -ru2 -- "FAIL: ${label}: exit ${rc}, output:"
        print -ru2 -- "${out}"
        load_time_test_failed=1
    else
        print -r -- "ok   ${label}"
    fi
}

#: Heredocs fail as they do in a read-only sandbox (Codex's default).
load-time-test-check 'no temp files (top-level heredocs)' \
    command env TMPPREFIX=/nonexistent-dir/zsh zsh -lc true

#: Redis is blocked, as it is for a sandboxed shell or early in a boot.
if ! command -v sandbox-exec > /dev/null 2>&1 ; then
    print -r -- 'skip no Redis: no sandbox-exec on this host (it is macOS only)'
elif ! command sandbox-exec -p '(version 1)(allow default)' true > /dev/null 2>&1 ; then
    #: A sandbox cannot be applied inside another, such as an agent's.
    print -r -- 'skip no Redis: sandbox-exec cannot apply a profile here (already in a sandbox?)'
else
    load-time-test-check 'no Redis (top-level memoi-eval, redism)' \
        command sandbox-exec -p '(version 1)(allow default)(deny network-outbound (remote ip "localhost:6379"))' \
        zsh -lc true
fi

if (( load_time_test_failed )) ; then
    print -ru2 -- 'FAIL: shell start printed output; look for top-level heredocs, command substitutions or Redis calls in zshlang'
    exit 1
fi
print -r -- 'ok: shell start prints nothing without temp files or Redis'
