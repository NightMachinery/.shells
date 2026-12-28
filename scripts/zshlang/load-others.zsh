typeset -g NIGHT_NO_EXPENSIVE
isNotExpensive || {
    re source "$NIGHTDIR"/zshlang/expensive/**/*.zsh(.)
}
# personal initializes a lot of vars, so it should be sourced first
test -z "$NIGHT_PERSONAL" || re source "$NIGHTDIR"/zshlang/personal/**/*.zsh(.)
run-on-each source "$NIGHTDIR"/zshlang/auto-load/**/*.zsh(.) #I have disabled dotfiles because vim and others create them for swap.

run-on-each source \
    "$NIGHTDIR"/zshlang/plugins/agent-session/agent-session.plugin.zsh \
    "$NIGHTDIR"/zshlang/plugins/tmux-z/tmux-z.plugin.zsh \
    "$NIGHTDIR"/zshlang/plugins/psiphon/psiphon.plugin.zsh \
    "$NIGHTDIR"/zshlang/plugins/paqet/paqet.plugin.zsh

#: Private functions, where that repository is cloned. See AGENTS.md, "Private Data".
psource ~/witching/zsh/witching.plugin.zsh

psource "$NIGHTDIR/zshlang/last.zsh"
