###
alias nohistory='unset HISTFILE' #disables history for current session

function history-enable {
    if test -z "$history_enable_nowarn" ; then
        ecerr "$0: Beware that this will still persist the history items before this was called"
    fi

    if [ -z "$HISTFILE" ]; then
        HISTFILE=$HOME/.zsh_history
    fi
}
history_enable_nowarn=y history-enable

if [[ -n "${ZSH_NOHISTORY}" ]] ; then
    #: Restarted by `zsh-restart' from a `nohistory' shell. Unset HISTFILE at
    #: the first prompt, not now: zsh reads the history file after the startup
    #: files, so Ctrl-R still finds old commands, and nothing new is written.
    unset ZSH_NOHISTORY
    function zsh-nohistory-restore {
        unset HISTFILE
        add-zsh-hook -d precmd zsh-nohistory-restore
        unfunction zsh-nohistory-restore
    }
    autoload -Uz add-zsh-hook
    add-zsh-hook precmd zsh-nohistory-restore
fi
##
export HISTSIZE=1000000
export SAVEHIST=1000000
## BASH only
export HISTFILESIZE=20000000
export HISTTIMEFORMAT="%m/%d/%Y %T "
###
unalias run-help &> /dev/null
autoload run-help
##
TIMEFMT="%J  %U user %S system %P cpu %*E total; max RSS %M"
# See TIMEFMT in zshall
# %M     The  maximum memory the process had in use at any time in kilobytes.
# See REPORTMEMORY REPORTTIME for automatically reporting big time/memory usage
##
