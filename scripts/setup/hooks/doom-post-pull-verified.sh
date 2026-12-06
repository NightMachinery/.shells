#!/bin/sh
# night-hook: doom.d post-merge and post-rewrite (pinned copy, from setup/hooks/install.zsh)
#
# After a pull, reload the changed Elisp into the running Emacs servers with
# the pinned copy of doom.d's githooks/reload-emacs beside this file, but only
# when HEAD and every commit the pull brought in (ORIG_HEAD..HEAD) carry a
# good, fully trusted signature. Otherwise skip the reload and print how to run
# it by hand once the commits have been read. It never fails the git command.
# reload-emacs itself honours DOOM_RELOAD=0 (skip) and DOOM_RELOAD=dry.

case "$(basename "$0")" in
    #: post-rewrite: $1 is "rebase" or "amend"; an amend brings nothing in.
    post-rewrite) [ "$1" = rebase ] || exit 0 ;;
esac

here="$(cd "$(dirname "$0")" && pwd)" || exit 0
old="$(git rev-parse -q --verify ORIG_HEAD)" || exit 0
new="$(git rev-parse -q --verify HEAD)" || exit 0

commits="$(git rev-list "${old}..${new}")" || exit 0
[ -n "${commits}" ] || commits="${new}"

bad=''
count=0
for c in ${commits} ; do
    #: fully: a good signature from a key not marked trusted (one fetched
    #: from a keyserver, say) does not count.
    if ! git -c gpg.minTrustLevel=fully verify-commit "${c}" > /dev/null 2>&1 ; then
        bad="${bad} $(git rev-parse --short "${c}")"
        count=$((count + 1))
    fi
done

if [ "${count}" -gt 0 ] ; then
    echo "doom.d reload: skipped, ${count} pulled commit(s) without a good signature:${bad}. After reading them, reload by hand: (cd \"$(pwd)\" && \"${here}/reload-emacs\" ${old} ${new})" >&2
    exit 0
fi

exec "${here}/reload-emacs" "${old}" "${new}"
