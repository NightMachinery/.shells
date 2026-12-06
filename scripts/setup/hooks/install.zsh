#!/bin/zsh -f
# usage: install.zsh [night.sh | doom.d]...    (default: both, where present)
#: Installs the night git hooks into a repository's own hooks directory as
#: pinned copies: plain files, not symlinks into the work tree, so a pull
#: cannot change what runs at the next commit. Updating them is a deliberate
#: re-run of this installer. Idempotent: an identical copy is left alone, a
#: changed one is shown as a diff and replaced. A hook that is not ours (no
#: `night-hook:' marker and not a symlink) is refused, never overwritten.
#: From zsh: [agfi:night-git-hooks-install].
emulate -R zsh
setopt pipefail

typeset -g night_hooks_src="${0:A:h}"

function h-night-hooks-git-dir {
    : "usage: h-night-hooks-git-dir <night.sh|doom.d>; sets REPLY to its absolute git dir"
    local repo="${1}" hooks_path
    REPLY=''
    case "${repo}" in
        night.sh)
            command vcsh night.sh rev-parse --absolute-git-dir 2>/dev/null | read -r REPLY || return 1
            hooks_path="$(command vcsh night.sh config --get core.hooksPath)"
            ;;
        doom.d)
            command git -C "${DOOMDIR:-${HOME}/doom.d}" rev-parse --absolute-git-dir 2>/dev/null | read -r REPLY || return 1
            hooks_path="$(command git -C "${DOOMDIR:-${HOME}/doom.d}" config --get core.hooksPath)"
            ;;
        *)
            print -ru2 -- "install.zsh: unknown repository: ${repo} (night.sh or doom.d)"
            return 1
            ;;
    esac
    if [[ -n "${hooks_path}" ]] ; then
        print -ru2 -- "install.zsh: ${repo} sets core.hooksPath (${hooks_path}); install the hooks there by hand."
        return 1
    fi
}

function h-night-hooks-pin-file {
    : "usage: h-night-hooks-pin-file <source> <destination>"
    local src="${1}" dest="${2}" tmp
    if [[ ! -r "${src}" ]] ; then
        print -ru2 -- "install.zsh: missing source ${src}"
        return 1
    fi
    if [[ -f "${dest}" && ! -L "${dest}" ]] && command cmp -s -- "${src}" "${dest}" ; then
        print -r -- "unchanged  ${dest}"
        return 0
    fi
    if [[ -L "${dest}" ]] ; then
        print -r -- "replacing the symlink ${dest} -> $(command readlink "${dest}") with a pinned copy"
        if [[ -e "${dest}" ]] && ! command cmp -s -- "${src}" "${dest}" ; then
            command diff -u -- "${dest}" "${src}"
        fi
    elif [[ -e "${dest}" ]] ; then
        if [[ "${dest:t}" != reload-emacs ]] && ! command grep -q 'night-hook:' -- "${dest}" ; then
            print -ru2 -- "install.zsh: ${dest} exists and is not ours; merge ${src} into it by hand."
            return 1
        fi
        print -r -- "updating   ${dest}:"
        command diff -u -- "${dest}" "${src}"
    fi
    tmp="${dest}.night-new.${$}"
    if command cp -- "${src}" "${tmp}" && command chmod 755 "${tmp}" && command mv -f -- "${tmp}" "${dest}" ; then
        print -r -- "installed  ${dest}"
        return 0
    fi
    command rm -f -- "${tmp}"
    return 1
}

function h-night-hooks-install-repo {
    : "usage: h-night-hooks-install-repo <night.sh|doom.d>"
    local repo="${1}" git_dir
    local -i failed=0
    h-night-hooks-git-dir "${repo}" || return 1
    git_dir="${REPLY}"
    command mkdir -p -- "${git_dir}/hooks" || return 1
    h-night-hooks-pin-file "${night_hooks_src}/pre-commit-gitleaks.zsh" "${git_dir}/hooks/pre-commit" || failed=1
    return "${failed}"
}

function h-night-hooks-install-main {
    local -a repos=( "$@" )
    local repo
    local -i failed=0
    if (( ${#repos} == 0 )) ; then
        repos=( night.sh )
        [[ -e "${DOOMDIR:-${HOME}/doom.d}/.git" ]] && repos+=( doom.d )
    fi
    for repo in "${repos[@]}" ; do
        h-night-hooks-install-repo "${repo}" || failed=1
    done
    if [[ -z "$(whence -p gitleaks)" && ! -x "${HOME}/.local/bin/gitleaks" ]] ; then
        print -ru2 -- "install.zsh: gitleaks is not installed; the pre-commit hook falls back to a basic built-in check until it is."
    fi
    return "${failed}"
}

h-night-hooks-install-main "$@"
