#!/bin/zsh -f
# night-hook: path-refresh (vcsh night.sh post-checkout, post-commit, post-merge, post-rewrite)
# setup/hooks/install.zsh copies this file, and path-cache.zsh beside it, into
# the hooks directory of vcsh night.sh, so a pull cannot change what runs.
# Run from the tree (an older install linked it there), it uses the tree's copy.
unsetopt BG_NICE
self="${0:A}"
if [[ -r "${self:h}/path-cache.zsh" ]] ; then
    lib="${self:h}/path-cache.zsh"
    root="${NIGHTDIR:-${HOME}/scripts}"
else
    root="${self:h:h}"
    lib="${root}/zshlang/basic/auto-load/path-cache.zsh"
fi
source "${lib}" || exit 1
h-night-path-cache-file
h-night-path-refresh "${root}" "${REPLY}" hook </dev/null >/dev/null 2>&1 &!
