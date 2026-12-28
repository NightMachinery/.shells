#!/bin/zsh -f
# Clear old entries out of a scratch directory. See docs/scratch-clean.md.
#
#   scratch-clean.zsh ROOT            # report only
#   scratch-clean.zsh ROOT --apply    # move old entries to ROOT/.scratch-trash,
#                                     # and delete what has been there a month
#
# An entry (a direct child of ROOT) is left alone when anything in it changed
# in the last $scratch_clean_days (14) days, when a program has a file in it
# open, when it holds git work that exists nowhere else, or when a line of
# ROOT/.scratch-keep names it ('#' starts a comment). ROOT's own AGENTS.md and
# CLAUDE.md always stay.

emulate -L zsh
setopt extended_glob null_glob glob_dots pipe_fail no_unset
umask 077

root="${${1:?usage: scratch-clean.zsh ROOT [--apply]}:A}"
mode="${2:-}"
days="${scratch_clean_days:-14}"
trash_days="${scratch_clean_trash_days:-30}"
trash="${root}/.scratch-trash"
now="$(command date +%s)"

die() { print -ru2 -- "$*" ; exit 1 }
[[ -z "$mode" || "$mode" == --apply ]] || die "unknown argument: ${mode}"
[[ "$days" == <1-> && "$trash_days" == <1-> ]] || die 'the day counts must be positive numbers'
# The drive may be away. A root this shallow would not be a scratch directory.
[[ -d "$root" ]] || die "not there: ${root}"
[[ "$root" == /*/*/* ]] || die "refusing such a short path: ${root}"
for tool in gfind git lsof ; do
    (( ${+commands[$tool]} )) || die "missing tool: ${tool}"
done

typeset -A keep
if [[ -e "${root}/.scratch-keep" ]] ; then
    # A keep list that cannot be read must not read as an empty one.
    lines="$(<"${root}/.scratch-keep")" || die 'cannot read .scratch-keep'
    for line in ${(f)lines} ; do
        line="${line%%\#*}"
        line="${${line##[[:space:]]#}%%[[:space:]]#}"
        [[ -n "$line" ]] && keep[$line]=1
    done
fi

# lsof exits 1 over files it may not look at, so judge it by its output.
open="$(lsof -n -P -F n 2>/dev/null)"
[[ -n "$open" ]] || die 'lsof listed nothing'

# git must not refresh an index here: that would make the entry look new.
quiet_git() {
    GIT_OPTIONAL_LOCKS=0 command git -c core.fsmonitor=false -c core.hooksPath=/dev/null \
        -c safe.directory='*' "$@" 2>/dev/null
}

# Prints why the entry's git content must stay, or nothing.
git_reason() {
    local entry="$1" found objects dir out
    local -a trees
    found="$(gfind "$entry" -name .git -type f -print -quit)" || { print -r -- 'could not be searched' ; return }
    [[ -n "$found" ]] && { print -r -- 'holds a linked git worktree' ; return }
    found="$(gfind "$entry" -name objects -type d -print)"
    for objects in ${(f)found} ; do
        dir="${objects:h}"
        [[ -e "${dir}/HEAD" && -d "${dir}/refs" ]] || continue
        trees=( "$dir"/worktrees/*(/) )
        (( ${#trees} )) && { print -r -- 'has linked git worktrees' ; return }
        if [[ "${dir:t}" == .git ]] ; then
            out="$(quiet_git -C "${dir:h}" status --porcelain)" || { print -r -- 'git could not check it' ; return }
            [[ -n "$out" ]] && { print -r -- 'has uncommitted git work' ; return }
        fi
        out="$(quiet_git --git-dir="$dir" for-each-ref --count=1)" || { print -r -- 'git could not check it' ; return }
        [[ -n "$out" ]] || continue
        out="$(quiet_git --git-dir="$dir" rev-list --max-count=1 HEAD --all --not --remotes)" || { print -r -- 'git could not check it' ; return }
        [[ -n "$out" ]] && { print -r -- 'has unpushed commits' ; return }
    done
}

print -r -- "$(command date '+%F %T') ${root} ${mode:-report only}"

for old in "$trash"/<20000101-99991231>(/) ; do
    then="$(command date -j -f '%Y%m%d' "${old:t}" +%s 2>/dev/null)" || continue
    (( now - then >= trash_days * 86400 )) || continue
    print -r -- "delete   ${old}"
    [[ "$mode" == --apply ]] && command rm -rf -- "$old"
done

for entry in "$root"/* ; do
    name="${entry:t}"
    [[ "$name" == (.scratch-trash|.scratch-keep|.DS_Store|AGENTS.md|CLAUDE.md) ]] && continue
    if (( ${+keep[$name]} )) ; then
        print -r -- "keep     ${name}: on the keep list"
        continue
    fi
    # ctime: unpacking an archive sets old, or even future, mtimes.
    newest="$(gfind "$entry" ! -name .DS_Store -printf '%C@\n' | command sort -n | command tail -1)" \
        && [[ -n "$newest" ]] || { print -r -- "keep     ${name}: could not be searched" ; continue }
    age=$(( (now - ${newest%.*}) / 86400 ))
    (( age >= days )) || continue
    if [[ "$open" == *$'\n'"n${entry}"(/|$'\n')* ]] ; then
        print -r -- "keep     ${name}: a program has it open"
        continue
    fi
    reason="$(git_reason "$entry")"
    if [[ -n "$reason" ]] ; then
        print -r -- "keep     ${name}: ${reason}"
        continue
    fi
    print -r -- "trash    ${name}: untouched for ${age} days, $(command du -sh -- "$entry" | command cut -f1 | command tr -d ' ')"
    if [[ "$mode" == --apply ]] ; then
        dest="${trash}/$(command date +%Y%m%d)"
        command mkdir -p -- "$dest" && [[ ! -e "${dest}/${name}" ]] \
            && command mv -n -- "$entry" "${dest}/" || print -r -- "failed   ${name}"
    fi
done
exit 0
