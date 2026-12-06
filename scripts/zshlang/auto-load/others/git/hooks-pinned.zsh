##
function night-git-hooks-install {
    : "usage: night-git-hooks-install [night.sh | doom.d]...
Installs or refreshes the pinned git hooks (gitleaks pre-commit, post-pull hooks). See setup/hooks/install.zsh."
    command zsh -f "${NIGHTDIR:-${HOME}/scripts}/setup/hooks/install.zsh" "$@"
}
##
