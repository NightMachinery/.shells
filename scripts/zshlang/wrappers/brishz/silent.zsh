#!/usr/bin/env -S zsh -f

alias gq=gquote
gquote () {
    if [[ "$1" == '!' ]] ; then
        print -r -- '!' "${(qq@)@[2,-1]}"
    else
        print -r -- "${(qq@)@}"
    fi
}

silence () {
    {
        eval "$(gquote "$@")"
    } &> /dev/null
}
##
silence "$@"
