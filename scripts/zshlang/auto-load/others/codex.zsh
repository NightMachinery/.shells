##
function h-codex-notify-suppressed-p {
    : "whether a Codex notify payload belongs to a task whose notifications are disabled"
    #: Realtime voice chat already has the user's attention; its successful-turn
    #: notify would only echo the conversation through the ordinary agent bell.
    #: The title is mutable (and user-controlled), while Codex records the stable
    #: source as `voice_chat' in its state database, so classify by that metadata.
    #:
    #: Fail open throughout: an unfamiliar payload, missing sqlite, a migration,
    #: or a locked database must not silence an ordinary Codex task.
    ##
    #: Claude Code's own shell runs commands under NO_BARE_GLOB_QUAL; the
    #: `(Nom)' below needs the option back to be a qualifier at all.
    setopt localoptions extendedglob bareglobqual
    local info="${1}"
    local config_home="${CODEX_HOME:-${HOME}/.codex}"

    whence -p sqlite3 >/dev/null 2>&1 || return 1

    local id
    id="$(h-bell-agent-payload-id "${info}" 2>/dev/null)" || return 1
    #: Codex thread ids are UUIDs. Restricting the interpolation to their safe
    #: alphabet also keeps the read-only SQL query data-only.
    [[ "${id}" == [0-9a-fA-F-]## && ${#id} == 36 ]] || return 1

    local db thread_source
    local -a state_dbs=( "${config_home}"/state_*.sqlite(Nom) )
    for db in "${state_dbs[@]}" ; do
        thread_source="$(command sqlite3 -readonly -batch -noheader \
            -cmd '.timeout 100' "${db}" \
            "SELECT thread_source FROM threads WHERE id = '${id}' LIMIT 1;" \
            2>/dev/null)" || continue
        test -n "${thread_source}" || continue

        [[ "${thread_source}" == voice_chat ]]
        return $?
    done

    return 1
}

function h-codex-notify {
    #: Usage: h-codex-notify [--pane=P] [--node=1] [--paseo=ID] <payload>. Codex appends the
    #: payload to its `notify' argv; the words before it are forwarded from
    #: Codex's environment by the shim in ~/.codex/config.toml, for
    #: [agfi:h-bell-agent-role] and [agfi:bell-paseo]. Only the bell wants them, not the ack.
    local -a forward=()
    while [[ "$1" == --(pane|node|paseo)=* ]] ; do
        forward+=("$1")
        shift
    done
    local info="$1"

    # ec "${info}" | jq . >> ~/logs/codex_notifs|| true
    #: These might leak private data, so only enable it if you need it for debugging.

    if h-codex-notify-suppressed-p "${info}" ; then
        #: Also take back an older notification from before this filter was
        #: loaded. Acknowledgement only removes this thread's grouped desktop
        #: notification and queued Telegram line; it never rings or posts.
        bell-codex-ack "${info}" || true
        return 0
    fi

    bell-codex "${forward[@]}" "${info}"
}
##
function codex-ask {
    local model="${codex_model:-gpt-5.2}" reasoning_effort="${codex_reasoning_effort:-high}" color="${codex_color}"
    local inargs prompt out opts=()
    in-or-args2 "$@" @RET
    prompt="${inargs[*]}"

    typeset -x DISABLE_BRISH=y
    #: To forcefully disable [agfi:bell-codex]

    out="$(gmktemp --suffix=.md)" @TRET

    if test -n "${model}" ; then
        opts+=(--model="${model}")
    fi
    if test -n "${color}" ; then
        opts+=(--color="${color}")
        #: always, never, auto
    fi

    (
        assert cdm ~/tmp/codex_ask @RET
        assert silent git init @RET

        ec "${prompt}" | revaldbg codex -c model_reasoning_effort="${reasoning_effort}" -c model_reasoning_summary="detailed" --search --ask-for-approval on-failure --sandbox read-only exec "${opts}" --output-last-message="${out}" -
    ) >&2 @RET

    if isTty ; then
        ecgray $'\n'"$0: saved last message to: ${out}"
    fi

    cat "${out}" |
        cat-copy-if-tty
}

function codex-ask-low {
    codex_reasoning_effort=low codex-ask "$@"
}

function codex-ask-med {
    codex_reasoning_effort=medium codex-ask "$@"
}
##
function codex {
    #: The bare launcher: no instruction sync, which [agfi:codex-m] does.
    ##
    agent_launch_sync_p=n h-agent-launch codex codex "$@"
}

#: codex-<alias> and codex-auto, one per Codex account signed in on this
#: machine: agent-desk writes and rewrites the file (see its docs, "Running
#: Codex on an account"). Loading it forks nothing and prints nothing.
if [[ -r "${AGENT_DESK_HOME:-${HOME}/.agents/desk}/shell/codex-accounts.zsh" ]] ; then
    source "${AGENT_DESK_HOME:-${HOME}/.agents/desk}/shell/codex-accounts.zsh"
fi

function codex-config-sync {
    : "[--check] merges the tracked Codex settings into ~/.codex/config.toml"
    #: Codex rewrites config.toml with machine state (trusted projects,
    #: notices, hook hashes, plugin and MCP paths), so only its stable settings
    #: are tracked, in configFiles/codex/config.base.toml. Tracked values win;
    #: everything else is left as Codex wrote it. Silent when nothing changes.
    #: See docs/codex-config.md.
    ##
    command uv run --quiet --no-project --with tomlkit python3 \
        "${NIGHTDIR}/python/codex_config_sync.py" \
        --base "${NIGHTDIR}/configFiles/codex/config.base.toml" "$@"
}

function codex-m {
    #: Keeps ~/.codex/AGENTS.md current with its sources; asks before
    #: launching with stale instructions.
    h-agents-md-sync-ask @RET
    codex-config-sync || ecerr "$0: codex-config-sync failed; launching with the current config.toml"

    memoi_expire=$(( 3600*24*1 )) reval-memoi codex-install
    #: run codex-install every once in a while
    ##
    ensure-array codex_security_opts
    local security_opts=( "${codex_security_opts[@]}" )
    if (( ${#security_opts[@]} == 0 )) ; then
        # security_opts=(--ask-for-approval on-failure --sandbox workspace-write)
    fi

    # -c model_reasoning_effort="high"
    #: Show the project and task name without the working spinner that triggers
    #: repeated Termux toasts. Thread-name generation can still briefly animate;
    #: TUI animations stay enabled. User arguments can override this default.
    #: See =docs/tmux-tty-title.md=.
    $proxyenv reval-ec codex "${security_opts[@]}" -c model_reasoning_summary="detailed" -c 'tui.terminal_title=["project-name","thread-name"]' -c tui.animations=true --search --approve-for-me "$@"
    # -c web_search="true"
    # -c model_verbosity="high"
    #
    # --ask-for-approval:
    # - untrusted: Only run "trusted" commands (e.g. ls, cat, sed) without  asking for user approval. Will escalate to the user if the model proposes  a command that is not in the "trusted" set
    # - on-failure: Run all commands without asking for user approval. Only asks  for approval if a command fails to execute, in which case it will  escalate to the user to ask for un-sandboxed execution
    # - on-request: The model decides when to ask the user for approval
    # - never: Never ask for user approval Execution failures are immediately returned to the model
}

function codex-long {
    : "Write the model-neutral long-context profile, then launch [agfi:codex-m]."
    local codex_home="${CODEX_HOME:-${HOME}/.codex}"
    command mkdir -p -- "$codex_home"
    command cat >| "$codex_home/long.config.toml" <<'EOF'
model_context_window = 872000
model_auto_compact_token_limit = 828400
EOF
    codex-m --profile long "$@"
}

function codex-yolo {
    codex_security_opts=(--dangerously-bypass-approvals-and-sandbox) codex-m "$@"
}
##
function h-codex-install-pre {
    h-npm-install-clean-staging '@openai/codex' @RET

    if isDeus ; then
        #: Not just the staging leftovers: throw away the install itself and
        #: let it be rebuilt from scratch.
        trs "$(h-npm-global-dir '@openai/codex')"
    fi
}

function codex-install-npm {
    h-codex-install-pre @RET

    reval-ecgray npm-install-npm '@openai/codex' @RET
    h-npm-install-report codex
}

function codex-install-pnpm {
    #: Currently broken. codex's darwin-arm64 payload unpacks to ~288MB, and
    #: its tarball is over the size where pnpm's worker-thread integrity check
    #: aborts the process; see [agfi:npm-install] for the mechanism. Kept so
    #: the pnpm route stays one word away once pnpm or node fixes it.
    ##
    h-codex-install-pre @RET

    reval-ecgray npm-install-pnpm '@openai/codex' @RET
    h-npm-install-report codex
}

function codex-install {
    : "usage: codex-install
Install the newest openai/codex release at least codex_install_cooldown_days (3) days old."
    #: Installs what chatgpt.com/codex/install.sh installs, where it installs
    #: it, without running that script: the GitHub release's
    #: codex-package-<target>.tar.gz, unpacked into
    #: $CODEX_HOME/packages/standalone/releases/<version>-<target>, selected
    #: through the `current' link there, and linked from ~/.local/bin/codex
    #: (and codex-code-mode-host on macOS). Shell profiles are not touched.
    #:
    #: Only stable `rust-v*' releases published at least
    #: codex_install_cooldown_days ago are candidates; `deus codex-install'
    #: takes the latest stable one. A newer installed version is kept, never
    #: downgraded (install-keep-newer-p). See docs/install-cooldown.md. The archive
    #: must match its line in the release's codex-package_SHA256SUMS, whose
    #: own digest must match GitHub's asset digest; without that file, the
    #: archive's GitHub asset digest is used, and with neither it refuses.
    #: A release whose archive does not look like the known package layout
    #: is refused as well. codex_install_dry_run_p=y stops after verifying.
    #:
    #: Unlike install.sh, it does not prune old releases (about 300M each),
    #: and it removes auto-update-version, as install.sh does for a pinned
    #: --release, so Codex's own background updater stays off.
    local cooldown_days="${codex_install_cooldown_days:-3}"
    local dry_run_p="${codex_install_dry_run_p:-n}"
    local codex_home="${CODEX_HOME:-${HOME}/.codex}"
    local bin_dir="${CODEX_INSTALL_DIR:-${HOME}/.local/bin}"
    local root="${codex_home}/packages/standalone"
    local releases_dir="${root}/releases"
    local current_link="${root}/current"
    ensure-cmd curl jq tar perl @RET

    local target cutoff
    target="$(h-codex-vendor-target)" @TRET
    cutoff="$(install-cooldown-cutoff "${cooldown_days}")" @TRET

    local -a rel
    rel=( "${(@f)$(h-codex-release-pick "${cutoff}" "${target}")}" ) @TRET
    local tag="${rel[1]}" published="${rel[2]}" package_digest="${rel[3]}" sums_digest="${rel[4]}"
    local version="${tag#rust-v}"
    local release_name="${version}-${target}"
    local release_dir="${releases_dir}/${release_name}"
    local package_asset="codex-package-${target}.tar.gz" sums_asset="codex-package_SHA256SUMS"

    local installed=''
    installed="$(h-codex-binary-version "${current_link}/bin/codex")" || installed=''
    ecgray "$0: candidate ${version} (published ${published}, cutoff ${cutoff:-none: deus}); installed ${installed:-none}"
    if install-keep-newer-p "${installed}" "${version}" ; then
        ecgray "$0: keeping ${installed}, newer than ${version} (install_downgrade_p=y to downgrade)"
        return 0
    fi
    if [[ "${installed}" == "${version}" ]] &&
        [[ "${current_link:A}" == "${release_dir:A}" ]] &&
        h-codex-release-dir-ok "${release_dir}" "${version}" "${target}" ; then
        ecgray "$0: up to date"
        return 0
    fi

    local tmp lock_fd='' staging=''
    tmp="$(gmktemp -d)" @TRET
    {
        local base="https://github.com/openai/codex/releases/download/${tag}"
        local package="${tmp}/${package_asset}" sums="${tmp}/${sums_asset}"
        reval-ecgray $proxyenv command curl --fail --silent --show-error --location \
            "${base}/${package_asset}" --output "${package}" @RET

        local expected=''
        if [[ -n "${sums_digest}" ]] ; then
            reval-ecgray $proxyenv command curl --fail --silent --show-error --location \
                "${base}/${sums_asset}" --output "${sums}" @RET
            if [[ "$(h-codex-sha256 "${sums}")" != "${sums_digest}" ]] ; then
                ecerr "$0: ${sums_asset} does not match its GitHub digest; refusing"
                return 1
            fi
            expected="$(command perl -sane 'print $F[0] if $F[1] eq $asset && $F[0] =~ /\A[0-9a-f]{64}\z/' \
                -- -asset="${package_asset}" "${sums}")" @TRET
            if [[ -z "${expected}" ]] ; then
                ecerr "$0: ${sums_asset} has no line for ${package_asset}; refusing"
                return 1
            fi
        elif [[ -n "${package_digest}" ]] ; then
            ecerr "$0: release ${tag} has no ${sums_asset}; checking GitHub's asset digest instead"
            expected="${package_digest}"
        else
            ecerr "$0: release ${tag} publishes no checksum for ${package_asset}; refusing"
            return 1
        fi

        local actual
        actual="$(h-codex-sha256 "${package}")" @TRET
        if [[ "${actual}" != "${expected}" ]] ||
            { [[ -n "${package_digest}" ]] && [[ "${actual}" != "${package_digest}" ]] } ; then
            ecerr "$0: ${package_asset} checksum mismatch; refusing (expected ${expected}, GitHub ${package_digest:-none}, got ${actual})"
            return 1
        fi
        ecgray "$0: ${package_asset} sha256 verified: ${actual}"

        #: Structure sanity check: relative paths only, and the known layout.
        local -a entries
        entries=( "${(@f)$(command tar -tzf "${package}")}" ) @TRET
        local e
        for e in "${entries[@]}" ; do
            if [[ "${e}" == /* || "/${e}/" == */../* ]] ; then
                ecerr "$0: unsafe path in archive: ${e}; refusing"
                return 1
            fi
        done
        for e in codex-package.json bin/codex bin/codex-code-mode-host codex-path/rg ; do
            if (( ! ${entries[(I)(./|)${e}]} )) ; then
                ecerr "$0: ${package_asset} lacks ${e}; unfamiliar layout, refusing"
                return 1
            fi
        done

        if bool "${dry_run_p}" ; then
            ecgray "$0: dry run; would install ${release_name}"
            return 0
        fi

        assert command mkdir -p "${releases_dir}" "${bin_dir}" @RET
        h-codex-install-lock "${root}/install.lock" @RET
        lock_fd="${REPLY}"

        if ! h-codex-release-dir-ok "${release_dir}" "${version}" "${target}" ; then
            staging="${releases_dir}/.staging.${release_name}.$$"
            command rm -rf -- "${staging}"
            assert command mkdir -p "${staging}" @RET
            assert command tar -xzf "${package}" -C "${staging}" @RET
            assert command chmod 0755 "${staging}/bin/codex" "${staging}/bin/codex-code-mode-host" \
                "${staging}/codex-path/rg" @RET
            for e in codex-resources/bwrap bin/codex-exec-server ; do
                if [[ -f "${staging}/${e}" ]] ; then
                    assert command chmod 0755 "${staging}/${e}" @RET
                fi
            done
            assert command ln -sf bin/codex "${staging}/codex" @RET
            command rm -rf -- "${release_dir}"
            assert command mv "${staging}" "${release_dir}" @RET
            staging=''
        fi
        if ! h-codex-release-dir-ok "${release_dir}" "${version}" "${target}" ; then
            ecerr "$0: ${release_dir} is incomplete or does not report version ${version}"
            return 1
        fi

        local previous_dir="${current_link:A}"
        h-codex-symlink-replace "${current_link}" "${release_dir}" "${root}/.current.$$" @RET
        #: install.sh's record of what it selected, which its pruning reads.
        local selection_id
        selection_id="$(LC_ALL=C command stat -c '%d %i %.9Z' "${current_link}" 2>/dev/null ||
            LC_ALL=C command stat -f '%d %i %Fc' "${current_link}")" || selection_id=''
        if [[ -n "${selection_id}" ]] ; then
            print -r -- "${release_name}"$'\n'"${previous_dir:t}"$'\n'"${selection_id}" >| "${root}/selection-history.tmp.$$" &&
                command mv -f "${root}/selection-history.tmp.$$" "${root}/selection-history"
        fi
        command rm -f -- "${root}/auto-update-version"

        h-codex-symlink-replace "${bin_dir}/codex" "${current_link}/bin/codex" "${bin_dir}/.codex.$$" @RET
        if isDarwin ; then
            h-codex-symlink-replace "${bin_dir}/codex-code-mode-host" \
                "${current_link}/bin/codex-code-mode-host" "${bin_dir}/.codex.$$" @RET
        fi

        local now
        now="$(h-codex-binary-version "${bin_dir}/codex")" @TRET
        ecbold "$0: Codex CLI ${now} installed (was ${installed:-none})"
    } always {
        if [[ -n "${lock_fd}" ]] ; then
            h-codex-install-unlock "${lock_fd}"
        fi
        if [[ -n "${staging}" ]] ; then
            command rm -rf -- "${staging}"
        fi
        command rm -rf -- "${tmp}"
    }
}

function h-codex-release-pick {
    : "usage: h-codex-release-pick <cutoff> <target>
Print the tag, publication time, package digest and SHA256SUMS digest of the
newest stable Codex release published by <cutoff> (any time if empty)."
    local cutoff="${1}" target="${2}"
    assert-args target @RET

    local page json found
    for page in {1..5} ; do
        json="$(h-github-api-get "repos/openai/codex/releases?per_page=100&page=${page}")" @TRET
        found="$(print -r -- "${json}" | command jq -r --arg cutoff "${cutoff}" \
            --arg pkg "codex-package-${target}.tar.gz" --arg sums "codex-package_SHA256SUMS" '
            def digest($name): [.assets[] | select(.name == $name) | (.digest // "")][0] // ""
                | sub("^sha256:"; "");
            [ .[] | select(.draft == false and .prerelease == false
                    and (.tag_name | startswith("rust-v"))
                    and ($cutoff == "" or .published_at <= $cutoff)
                    and ([.assets[].name] | index($pkg) != null)) ]
            | sort_by(.published_at) | last // empty
            | .tag_name, .published_at, digest($pkg), digest($sums)')" @TRET
        if [[ -n "${found}" ]] ; then
            print -r -- "${found}"
            return 0
        fi
        if [[ "$(print -r -- "${json}" | command jq 'length')" != 100 ]] ; then
            break
        fi
    done
    ecerr "$0: no stable Codex release for ${target} published by ${cutoff:-now}"
    return 1
}

function h-github-api-get {
    : "usage: h-github-api-get <api-path>
Print a GitHub REST API response, through gh when it works, else curl without a token."
    local api_path="${1}"
    assert-args api_path @RET

    local out
    if isdefined-cmd gh && out="$(command gh api "${api_path}" 2>/dev/null)" ; then
        print -r -- "${out}"
        return 0
    fi
    $proxyenv command curl --fail --silent --show-error --location \
        --header 'Accept: application/vnd.github+json' "https://api.github.com/${api_path}"
}

function h-codex-vendor-target {
    : "usage: h-codex-vendor-target
Print the Rust target of this machine's Codex package, as install.sh picks it."
    local os arch
    case "$(command uname -s)" in
        (Darwin) os=darwin ;;
        (Linux) os=linux ;;
        (*) ecerr "$0: unsupported OS" ; return 1 ;;
    esac
    case "$(command uname -m)" in
        (x86_64|amd64) arch=x86_64 ;;
        (arm64|aarch64) arch=aarch64 ;;
        (*) ecerr "$0: unsupported architecture" ; return 1 ;;
    esac
    if [[ "${os}" == darwin && "${arch}" == x86_64 ]] &&
        [[ "$(command sysctl -n sysctl.proc_translated 2>/dev/null)" == 1 ]] ; then
        arch=aarch64
    fi
    if [[ "${os}" == darwin ]] ; then
        print -r -- "${arch}-apple-darwin"
    else
        print -r -- "${arch}-unknown-linux-musl"
    fi
}

function h-codex-sha256 {
    command perl -MDigest::SHA -e 'print Digest::SHA->new(256)->addfile($ARGV[0])->hexdigest' -- "${1}"
}

function h-codex-binary-version {
    : "usage: h-codex-binary-version <codex-binary>"
    local bin="${1}"
    [[ -x "${bin}" ]] || return 1
    local out
    out="$("${bin}" --version 2>/dev/null)" || return 1
    local -a lines=( "${(@f)out}" )
    out="${lines[1]##* }"
    [[ -n "${out}" ]] || return 1
    print -r -- "${out}"
}

function h-codex-release-dir-ok {
    : "usage: h-codex-release-dir-ok <dir> <version> <target>
Succeed when <dir> holds a complete package release of <version>, as install.sh checks it."
    local dir="${1}" version="${2}" target="${3}"
    [[ -d "${dir}" && "${dir:t}" == "${version}-${target}" ]] || return 1
    [[ -f "${dir}/codex-package.json" && -x "${dir}/bin/codex" && -x "${dir}/bin/codex-code-mode-host" &&
        -x "${dir}/codex" && -x "${dir}/codex-path/rg" ]] || return 1
    if command grep -Eq '"execServer"[[:space:]]*:' "${dir}/codex-package.json" ; then
        [[ -x "${dir}/bin/codex-exec-server" ]] || return 1
    fi
    if [[ "${target}" == *linux* ]] ; then
        [[ -x "${dir}/codex-resources/bwrap" ]] || return 1
    fi
    [[ "$(h-codex-binary-version "${dir}/bin/codex")" == "${version}" ]]
}

function h-codex-symlink-replace {
    : "usage: h-codex-symlink-replace <link> <target> <tmp-link>
Point <link> at <target> by renaming a new link over it."
    local link="${1}" link_target="${2}" tmp_link="${3}"
    command rm -f -- "${tmp_link}"
    command ln -s "${link_target}" "${tmp_link}" || return $?
    #: GNU mv -T, BSD mv -h: replace the link itself, not what it points to.
    command mv -Tf "${tmp_link}" "${link}" 2>/dev/null && return 0
    command mv -hf "${tmp_link}" "${link}" 2>/dev/null && return 0
    command rm -f -- "${link}"
    command mv -f "${tmp_link}" "${link}"
}

function h-codex-install-lock {
    : "usage: h-codex-install-lock <lock-file>
Take install.sh's lock; REPLY gets the fd for h-codex-install-unlock."
    #: install.sh locks with lockf on macOS (an fcntl lock, as zsystem flock
    #: takes) and with flock(1) on Linux.
    local lock_file="${1}" fd
    : >> "${lock_file}" || return $?
    if isDarwin ; then
        zmodload zsh/system
        zsystem flock -t 600 -f fd "${lock_file}" || return $?
    else
        exec {fd}>>"${lock_file}" || return $?
        command flock -w 600 "${fd}" || { exec {fd}>&- ; return 1 }
    fi
    REPLY="${fd}"
}

function h-codex-install-unlock {
    local fd="${1}"
    if isDarwin ; then
        zsystem flock -u "${fd}"
    else
        exec {fd}>&-
    fi
}
##
function codex-clean-text {
    in-or-args "$@" |
        perl -CSD -pe 's/\x{258C}//g' |
        cat-copy-if-tty
}
##
function h-codex-status-agent-quotas-p {
    #: Whether this =codex-status= call can be answered by the agent-quotas
    #: daemon. Not when it asks for something only =codex_status.py= does:
    #: `swap' (it rewrites `auth.json'), a Codex profile, extra Codex args, the
    #: per-family =--limits= regex, a second =CODEX_HOME=, or any flag the
    #: =agent-quotas codex-status= subcommand does not know.
    #: Usage: h-codex-status-agent-quotas-p [user-arg...]
    ##
    local profile="${codex_status_profile:-}"
    local limits="${codex_status_limits:-${CODEX_STATUS_LIMITS:-}}"
    local codex_home="${CODEX_HOME:-}"
    ensure-array codex_status_args

    [[ "${1:-}" == status ]] && shift
    test -z "${profile}" || return 1
    test -z "${limits}" || return 1
    (( ${#codex_status_args} == 0 )) || return 1
    #: The daemon reads the default home; a session on another one keeps the
    #: script, which reads whatever =CODEX_HOME= says.
    if test -n "${codex_home}" && [[ "${codex_home:A}" != "${${:-${HOME}/.codex}:A}" ]] ; then
        return 1
    fi

    h-agent-quotas-args-ok '--all --no-all --color= --dark-mode= --dark-theme= --direct --full-pct= --json --light-theme= --refresh --true-color=' "$@" &&
        h-agent-quotas-p
}

function codex-status {
    : "usage: codex-status [status|swap] [flags...]
Every Codex auth snapshot's identity and rate limits; see docs/codex_status.md."
    #: Asks the agent-quotas daemon when it answers
    #: ([agfi:h-codex-status-agent-quotas-p]), else runs =codex_status.py=.
    ##
    bella_zsh_disable1

    if h-codex-status-agent-quotas-p "$@" ; then
        local aq_strip_ansi_p="${codex_status_strip_ansi_p:-n}"
        local aq_full_pct="${codex_status_full_pct:-}"

        [[ "${1:-}" == status ]] && shift
        local aq_args=()
        bool "${aq_strip_ansi_p}" && aq_args+=(--color never)
        test -n "${aq_full_pct}" && aq_args+=(--full-pct "${aq_full_pct}")

        #: Ours first, so the caller's explicit flags win. =deus= reaches it
        #: as =deusvult=; the timeout and retries are the daemon's business.
        command agent-quotas codex-status "${aq_args[@]}" "$@"
        return $?
    fi

    local codex_status_timeout_s="${codex_status_timeout_s:-60}"
    local codex_status_retries="${codex_status_retries:-10}"
    local codex_status_profile="${codex_status_profile:-}"
    local codex_status_cd="${codex_status_cd:-$HOME/tmp}"
    local codex_status_strip_ansi_p="${codex_status_strip_ansi_p:-n}"

    ensure-array codex_status_args
    local codex_args=("${codex_status_args[@]}")

    if ! command -v -- codex_status.py >/dev/null 2>&1 ; then
        ecerr "codex-status: codex_status.py not found in PATH"
        return 127
    fi
    local script_args=(--timeout "${codex_status_timeout_s}" --retries "${codex_status_retries}")
    if test -n "${codex_status_profile}" ; then
        script_args+=(--profile "${codex_status_profile}")
    fi
    if test -n "${codex_status_cd}" ; then
        script_args+=(--cd "${codex_status_cd}")
    fi
    if bool "${codex_status_strip_ansi_p}" ; then
        script_args+=(--color never)
    fi

    local arg
    for arg in "${codex_args[@]}" ; do
        script_args+=(--codex-arg "${arg}")
    done

    (
        cdm ~/tmp/.codex-status/

        $proxyenv revaldbg command codex_status.py "$@" "${script_args[@]}"
    )
}
alias cs='codex-status'

function h-codex-status-gauges {
    : "prints Codex's usage windows, one per line, tab separated:
<auth alias>.<window> (5h, 7d, or the slot), percent used, reset epoch or -"
    #: The reader [agfi:agent-usage-reset-wait] compares from poll to poll.
    #: `.quota.windows', for the reason [agfi:h-codex-status-arm-auth] gives:
    #: those are what block ordinary usage, not the per-model families. A
    #: window is named by its length, since which slot holds which window
    #: depends on the plan.
    #:
    #: Two retries rather than the report's ten: a waiter reads again in a
    #: few minutes anyway, and a read stuck retrying only delays its count of
    #: failures.
    ##
    local codex_status_retries="${codex_status_retries:-2}"

    ensure-cmd jq @RET

    #: Not `@TRET': with several auths one failing makes the report exit
    #: nonzero, and the others' windows are still good readings.
    local json
    json="$(codex_status_strip_ansi_p=y codex-status --json 2>/dev/null)" || true

    local out
    out="$(ec "${json}" | command jq -r '
        .authFiles[]? | select(.ok == true)
        | ((.alias // "auth") | gsub("[^A-Za-z0-9_-]"; "_")) as $a
        | (.quota.windows // [])[]
        | select((.usedPercent | type) == "number")
        | [ $a + "." + ({"300": "5h", "10080": "7d"}[(.windowDurationMins // "" | tostring)]
                        // ((.key // "window") | gsub("[^A-Za-z0-9_-]"; "_"))),
            (.usedPercent | round | tostring),
            ((.resetsAt | numbers | floor | tostring) // "-") ]
        | @tsv' 2>/dev/null)" || out=''

    test -n "${out}" || return 1
    ec "${out}"
}
##
#: Waiting out a Codex rate limit, and picking the threads back up once it
#: lifts. Only *when* the limit resets and *what to say* about it are Codex's;
#: arming the one-shot job, waiting out the clock, the idle gate and the
#: delivery are agent-neutral and live in =agent-usage.zsh=. See
#: =docs/agent-usage-armed.md= and =docs/codex_status.md=.
#:
#: Two things are worth knowing before reading the code.
#:
#: There are no =-auto-continue-kitty-fz= / =-auto-continue-tmux-fz= / =-auto-continue-frontmost=
#: variants here, where Claude Code has three. Codex accepts a message for a
#: thread by *name* (`codex queue --thread'), so a resume needs no kitty
#: window, no tmux pane, no keyboard focus and no awake display, and it cannot
#: land in the wrong place. Queueing dominates typing, so it is the only
#: delivery, and every Codex row either picker offers is mapped to a
#: `codex:<thread>' target by [agfi:h-agent-usage-continue-rows-to-targets]
#: rather than to a window or a pane. That is also why the rows are widened to
#: every live thread, not only those showing in a window.
#:
#: =averageUsage.firstTimeToReset= is present only when EVERY checked auth
#: file is exhausted, so its absence does not mean "no reset is coming" -- it
#: means another auth still has room, and the move is to `swap' rather than to
#: wait. Arming then would only tell you hours later what the report is
#: telling you now, so we decline and say so.
##
function codex-status-armed-sessions {
    #: The tmux session Codex's armed job lives in, one per line. Plural,
    #: and a function rather than a literal, so it stays interchangeable with
    #: [agfi:claude-code-usage-armed-sessions] for anything gathering every
    #: agent's sessions at once.
    ##
    ec 'codex-status-armed'
}

function h-codex-status-reset-credit-note {
    #: A free "Full reset" grant ends a wait early, so say so at arm time:
    #: being told to come back in six days is the moment you want to know the
    #: wait is skippable. Reported, never redeemed -- spending a one-off grant
    #: is the user's call.
    #: Usage: h-codex-status-reset-credit-note <json>
    ##
    local json="${1}"
    test -n "${json}" || return 0

    local count
    count="$(ec "${json}" | jq -r '
        [.authFiles[]? // .
         | .quota.resetCredits.availableCount // 0] | add // 0')" || return 0

    if test -n "${count}" && (( count > 0 )) ; then
        local titles
        titles="$(ec "${json}" | jq -r '
            [.authFiles[]? // .
             | .quota.resetCredits.credits[]?
             | select(.status == "available") | .title]
            | unique | join(", ")')" || titles=''
        ecgray "$0: ${count} reset credit(s) available${titles:+ (${titles})} -- the wait can be skipped"
    fi
}

function h-codex-status-arm {
    #: Arms, or re-arms, a one-shot job for when Codex's quota comes back.
    ##
    ensure-cmd jq @RET

    local session
    session="$(codex-status-armed-sessions)" @TRET

    #: ANSI stripped, because the JSON is about to be parsed rather than read:
    #: [agfi:codex-status] passes our arguments before its own, so =--json=
    #: reaches the script cleanly.
    local json
    json="$(codex_status_strip_ansi_p=y codex-status --json)" @TRET

    #: `select' rather than a `// ""' default on each field, so the two
    #: columns are either both there or the output is empty: a defaulted alias
    #: beside an absent deadline would collapse to one field and be read as
    #: the deadline.
    local out
    out="$(ec "${json}" |
        jq -r '.averageUsage
            | select(.firstTimeToReset != null)
            | [(.firstTimeToReset | tostring), (.firstTimeToResetAlias // "?")]
            | @tsv')" @TRET

    local deadline="${out%%$'\t'*}" auth_alias="${out#*$'\t'}" msg=''
    if test -n "${deadline}" ; then
        msg="Codex (${auth_alias}): quota reset, usage available again"
    else
        if ! isDeus ; then
            ecgray "$0: usage already possible (some auth has quota), not arming (use \`deus\` to arm anyway)"
            return 0
        fi

        #: deus: arm for the earliest rollover among the auth files that
        #: answered, whether or not anything is exhausted, so the mechanism can
        #: be exercised without first running every account dry.
        #:
        #: The EARLIEST reset the auth reports anywhere, not
        #: `.rateLimits.primary': which slot holds the short window is
        #: plan-dependent, and on plans reporting a single weekly window
        #: `primary' IS that weekly one -- a week away, which exercises
        #: nothing. Per-model families are included here, and only here,
        #: because deus wants the soonest thing that will visibly roll over;
        #: the real arm above deliberately ignores them, since a spent
        #: per-model budget does not block ordinary usage.
        #:
        #: Read from the raw `.rateLimitsByLimitId' rather than `.quota.limits',
        #: which hides idle families -- and an idle family is exactly the one
        #: with a rollover soon. `.rateLimits.primary' stays as a fallback for
        #: a report predating `.quota'.
        #:
        #: `numbers' drops a null or a missing reset time rather than letting
        #: it sort to the front and arm us for the epoch.
        out="$(ec "${json}" |
            jq -r '[.authFiles[]
                    | select(.ok)
                    | {at: ([ (.quota.windows // [])[]?.resetsAt,
                              (.rateLimitsByLimitId // {} | .[]? | (.primary.resetsAt, .secondary.resetsAt)),
                              .rateLimits.primary.resetsAt ]
                            | map(numbers) | min),
                       alias: (.alias // "?")}
                    | select(.at != null)]
                | sort_by(.at) | first
                | select(. != null)
                | [(.at | tostring), .alias]
                | @tsv')" @TRET

        deadline="${out%%$'\t'*}"
        auth_alias="${out#*$'\t'}"
        if test -z "${deadline}" ; then
            ecgray "$0: no primary reset time in the report, not arming"
            return 0
        fi

        msg="Codex (${auth_alias}): earliest window rolled over"
    fi

    h-codex-status-reset-credit-note "${json}"

    #: A reset time arrives as a float often enough to matter, and integer
    #: arithmetic on one aborts rather than rounds. [agfi:h-agent-usage-arm]
    #: strips it too; doing it here as well keeps what we hand over honest
    #: rather than relying on the callee to clean it up.
    deadline="${deadline%.*}"

    #: `local' is dynamically scoped in zsh, so the picker inside the arm sees
    #: these without anything being exported. Only Codex rows, because only a
    #: Codex thread is unblocked by a Codex quota reset -- unlike Claude's
    #: kitty picker, which deliberately offers every agent.
    #:
    #: `all' rather than the default `windows': a thread is queueable whether
    #: or not anything happens to be showing it.
    #:
    #: `agent_usage_continue_via' is deliberately left alone. The kitty picker
    #: is the one that lists threads with no pane, and the tmux picker maps
    #: Codex rows to the same queue targets, so either choice works and the
    #: user's stays honoured.
    local agent_session_agents=codex
    local agent_session_live_rows_scope=all

    h-agent-usage-arm "${session}" "${deadline}" "${msg}"
}

#: Utilization at or above which one auth's window counts as blocking it. The
#: per-auth twin of =claude_code_usage_arm_full_pct=; only
#: [agfi:h-codex-status-arm-auth] reads it, since the all-auths arm above
#: leaves "exhausted" to the script.
typeset -g codex_status_arm_full_pct="${codex_status_arm_full_pct:-100}"

function h-codex-status-active-alias {
    #: The alias of the auth the running Codex was started with: the
    #: `auth_<alias>.json' snapshot whose bytes match `auth.json', else `auth',
    #: which is the label =codex_status.py= gives the bare file
    #: (`alias_from_auth_path'). The same rule as its
    #: `workspace_name_from_matching_auth_alias', so the scope
    #: [agfi:h-agent-auto-continue-scope] derives here names the same
    #: `.authFiles[].alias' the report prints.
    ##
    setopt localoptions bareglobqual

    local home
    home="$(h-codex-session-home)" @RET
    local bare="${home}/auth.json"
    test -e "${bare}" || return 1

    local f
    for f in "${home}"/auth[._-]*.json(N.) ; do
        if command cmp -s -- "${bare}" "${f}" ; then
            ec "${${f:t:r}#auth[._-]}"
            return 0
        fi
    done

    ec auth
}

function h-codex-status-arm-auth {
    #: Arms, or re-arms, a one-shot job for when ONE auth's quota comes back,
    #: unlike [agfi:h-codex-status-arm], which waits for every auth to be
    #: exhausted because a person can `swap'. A running thread cannot: it is
    #: signed in to one auth and stays blocked until that one resets, which is
    #: what [agfi:agent-auto-continue-check] is waiting on.
    #:
    #: The verdict comes from =codex_status.py='s `.quota' rather than being
    #: re-derived here: which windows a plan reports is not fixed (prolite
    #: reports one weekly window and no secondary), and a second copy of that
    #: rule in jq is a second copy to get wrong. `.quota.resetsAt' is already
    #: the LATEST reset among the blocked windows -- a short rollover buys
    #: nothing while a longer window is spent -- and `--full-pct' hands our
    #: threshold to the script so both agree on what "spent" means.
    #: Usage: h-codex-status-arm-auth <session> <alias>
    ##
    local full_pct="${codex_status_arm_full_pct:-100}"

    local session="${1}" auth_alias="${2}"
    assert-args session auth_alias @RET

    ensure-cmd jq @RET

    local json
    json="$(codex_status_strip_ansi_p=y codex-status --json --full-pct "${full_pct}")" @TRET

    local auth
    auth="$(ec "${json}" | jq -c --arg alias "${auth_alias}" \
        '[.authFiles[]? | select(.alias == $alias)] | first | select(. != null)')" || auth=''
    if test -z "${auth}" ; then
        ecerr "$0: no auth named ${auth_alias} in the report"
        return 1
    fi
    if ! ec "${auth}" | jq -e '.ok' >/dev/null ; then
        ecerr "$0: ${auth_alias}: $(ec "${auth}" | jq -r '.error // "status check failed"')"
        return 1
    fi

    #: `.quota' carries the verdict, the deadline and the human reasons. The
    #: `numbers' guard stays: a blocked auth whose windows report no reset time
    #: must not arm us for the epoch.
    local blocked_p reasons
    blocked_p="$(ec "${auth}" | jq -r '.quota.blocked // false')" || blocked_p=false
    integer blocked_at=0
    blocked_at="$(ec "${auth}" | jq -r '(.quota.resetsAt | numbers) // 0')" || blocked_at=0
    blocked_at=${blocked_at%.*}
    reasons="$(ec "${auth}" | jq -r '[.quota.reasons[]?] | join(", ")')" || reasons=''

    integer deadline=0
    local msg=''
    if ! bool "${blocked_p}" || (( blocked_at == 0 )) ; then
        if ! isDeus ; then
            ecgray "$0: ${auth_alias}: usage already possible, not arming (use \`deus\` to arm anyway)"
            return 0
        fi

        #: deus: the earliest rollover this auth reports anywhere, so the
        #: mechanism can be exercised without running the account dry. Not
        #: `primary', because which slot holds the short window is
        #: plan-dependent and on a single-window plan `primary' is the weekly
        #: one. Per-model families count here, and only here -- see the twin
        #: branch in [agfi:h-codex-status-arm].
        deadline="$(ec "${auth}" | jq -r '
            [ (.quota.windows // [])[]?.resetsAt,
              (.rateLimitsByLimitId // {} | .[]? | (.primary.resetsAt, .secondary.resetsAt)),
              .rateLimits.primary.resetsAt ]
            | map(numbers) | min // 0')" || deadline=0
        deadline=${deadline%.*}
        if (( deadline == 0 )) ; then
            ecgray "$0: ${auth_alias}: no reset time in the report, not arming"
            return 0
        fi
        msg="Codex (${auth_alias}): earliest window rolled over"
    else
        deadline=${blocked_at}
        msg="Codex (${auth_alias}): ${reasons:-quota} reset, usage available again"
    fi

    h-codex-status-reset-credit-note "${auth}"

    #: Same picker narrowing as [agfi:h-codex-status-arm], for a caller that
    #: presets no targets.
    local agent_session_agents=codex
    local agent_session_live_rows_scope=all

    h-agent-usage-arm "${session}" "${deadline}" "${msg}"
}

function h-codex-status-arm-schedule {
    #: Arming without printing a report, for when the report is already in
    #: front of you. The =h-= says the =-notify= forms below are the intended
    #: way in, not that this is off limits.
    ##
    h-codex-status-arm "$@"
}

function codex-status-notify {
    #: The ordinary report, then a notification armed for the reset. Mirrors
    #: [agfi:claude-code-usage-fable-notify].
    ##
    local retcode=0
    codex-status "$@" || retcode=$?

    if (( retcode == 0 )) ; then
        #: =>&2= because our stdout may be a JSON document a caller is about
        #: to parse; non-fatal because a failed schedule must not make a
        #: working report look broken.
        h-codex-status-arm-schedule >&2 || true
    fi

    return "${retcode}"
}

#: The report plus an arm whose action is to pick the threads back up, rather
#: than merely to announce that it is possible. One entry point, not three:
#: see the delivery note at the top of this block.
aliasfnq codex-status-auto-continue-fz \
    agent_usage_arm_action=continue \
    codex-status-notify

aliasfn csc codex-status-auto-continue-fz

#: Cancelling and reporting are the same act whatever armed the job, so both
#: are the shared helpers over the session Codex owns. Named arguments still
#: narrow it, which is only useful when a caller knows the session by name.
function codex-status-armed-cancel {
    local sessions=("$@")
    if (( ${#sessions} == 0 )) ; then
        sessions=("${(@f)$(codex-status-armed-sessions)}")
    fi

    h-agent-usage-armed-cancel "${sessions[@]}"
}

function codex-status-armed-status {
    local sessions=("$@")
    if (( ${#sessions} == 0 )) ; then
        sessions=("${(@f)$(codex-status-armed-sessions)}")
    fi

    h-agent-usage-armed-status "${sessions[@]}"
}
##
function image2remote {
    local input="${1}"
    if test -e "${input}" ; then
        reval-ecgray pbadd "${input}" @RET
    fi

    local fullhost="${fullhost:-pinky}"
    assert-args fullhost @RET

    local name="${EPOCHSECONDS}.png"
    local dest="tmp/screenshots/${name}"
    local src="${HOME}/${dest}"

    (
        cdtmp @RET

        assert pngpaste "${src}" @RET
        icat "${src}" || true

        assert reval-ecgray rsp-safe --mkpath -- "${src}" "${fullhost}:${dest}" @RET
    ) >&2 @RET

    ec "Look at \`~/${dest}\`. " |
        cat-copy-if-tty

    bell-sonic-fx-zone-moved
}
alias ire='image2remote'
##
function codex-auth2remote {
    local fullhost="${fullhost:-pinky}"
    assert-args fullhost @RET

    reval-ec rsp-safe ~/.codex/auth.json "${fullhost}:.codex/"
}
alias a2r='codex-auth2remote'

function codex-auth-from-remote {
    local fullhost="${fullhost:-pinky}"
    assert-args fullhost @RET

    reval-ec rsp-safe "${fullhost}:.codex/auth.json" ~/tmp/.codex-auths/"auth_$(str2filename-ascii ${fullhost}).json"
}
##
function codex-pioneer {
    #: @duplicateCode/60059a732ea0ddc623c1c01e78587d11
    ##
    local -x PIONEER_API_KEY="${pioneer_api_key}"

    codex \
        -c 'model_provider="pioneer"' \
        -c 'model="gpt-5.5"' \
        -c 'model_providers.pioneer.name="Pioneer"' \
        -c 'model_providers.pioneer.base_url="https://api.pioneer.ai/v1"' \
        -c 'model_providers.pioneer.wire_api="responses"' \
        -c 'model_providers.pioneer.env_key="PIONEER_API_KEY"' \
        -c 'model_providers.pioneer.request_max_retries=10' \
        -c 'model_providers.pioneer.stream_max_retries=10' \
        -c 'tui.status_line=["model-with-reasoning","current-dir","context-used"]' \
        -c 'features.plugins=false' \
        -c 'check_for_update_on_startup=false' \
        -c 'include_permissions_instructions=false' \
        "$@"
    #: [[id:1d18fd68-ab63-417f-9d17-93c965b48f5e][Codex + Pioneer: interactive =403 Forbidden=; root cause & mitigations]]
}
##

# Check whether Pioneer's /v1/responses streaming has been fixed for a model.
# Usage: pioneer-responses-test-streaming [gpt-5.5]
function pioneer-responses-test-streaming {
    emulate -L zsh
    local model="${1:-gpt-5.5}"
    local key="${PIONEER_API_KEY:-${pioneer_api_key}}"
    if [[ -z "$key" ]]; then
        print -u2 "pioneer-responses-test-streaming: no API key (set \$PIONEER_API_KEY or \$pioneer_api_key)"
        return 2
    fi

    local body
    body=$($proxyenv curl-bearer "${key}" -s --max-time 60 \
        -N https://api.pioneer.ai/v1/responses \
        -H "Content-Type: application/json" \
        -H "Accept: text/event-stream" \
        -d "{\"model\":\"${model}\",\"input\":\"Reply with exactly STREAMOK\",\"stream\":true}" 2>&1)

    local delta_text
    delta_text=$(print -r -- "$body" \
        | grep '"type": "response.output_text.delta"' \
        | grep -oE '"delta": ?"[^"]*"' \
        | sed -E 's/"delta": ?"//; s/"$//' \
        | tr -d '\n')

    if [[ -n "$delta_text" ]]; then
        print -r -- "✅ $model: streaming FIXED — deltas received: ${delta_text}"
        return 0
    elif print -r -- "$body" | grep -q 'output_text.done'; then
        print -r -- "❌ $model: streaming STILL BROKEN — stream completed with NO text deltas (upstream bug)"
        return 1
    else
        print -r -- "⚠️  $model: no stream events — request error. Raw head:"
        print -r -- "$body" | head -c 600
        return 1
    fi
}
##
