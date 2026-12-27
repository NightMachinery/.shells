#!/usr/bin/env zsh
# Words must survive `eval "$(gquote ...)"` unchanged. Run with: zsh -f this-file

setopt pipefail
typeset -gr root="${0:A:h:h}"
typeset -i failures=0

#: Only the functions under test: core.zsh itself expects the whole setup.
function ec { print -r -- "$@" }
for name in h-gquote-words gquote-simple gquote gquote-to run-on-each ; do
    body="$(command awk -v name="$name" '
        $0 ~ "^function " name "[ (]" { on = 1 }
        on { print }
        on && /^}/ { exit }' "$root/basic/core.zsh")"
    [[ -n "$body" ]] || { print -ru2 -- "FAIL: no $name in core.zsh" ; exit 1 }
    eval "$body"
done
eval "$(command awk '/^function m_doc\(/ { on = 1 } on { print } on && /^}/ { exit }' "$root/basic/magicmacros.zsh")"

function check { [[ "$2" == "$3" ]] || { print -ru2 -- "FAIL: $1: ${(V)3}, not ${(V)2}" ; failures+=1 } }
function keep { got=( "$@" ) }

words=( ls 'a b' a=b =ls '~/x' '' "it's" 'a%b' '{a,b}' '^x' '#x' -n '[' '*' '\ls' '$x' '`id`' $'a\nb' 'é'
    $'1\u009c\';pwn=1;#.epub' $'1\x1c\';pwn=1;#.epub' $'\x9c\';pwn=1;#' $'\u3000;pwn=1;#' )
typeset -g pwn=0 quoted
typeset -ga got
for word in "${words[@]}" ; do
    eval "keep $(gquote "$word")"        ; check gquote "$word" "$got[1]"
    eval "keep $(gquote "$word" "$word")" ; check 'gquote, second' "$word" "$got[2]"
    eval "keep $(gquote-simple "$word" "$word")" ; check gquote-simple "$word" "$got[2]"
    gquote-to quoted "$word" "$word" ; eval "keep $quoted" ; check gquote-to "$word" "$got[1]"
    run-on-each keep "$word" ; check run-on-each "$word" "$got[1]"
    eval "$(m_doc "$word" f '' help)" ; check 'words run as code' 0 "$pwn"
done
check 'a plain command' 'ls -n' "$(gquote-simple ls -n)"
check 'negation' "! 'a b'" "$(gquote '!' 'a b')"

(( failures == 0 )) || { print -ru2 -- "$failures failed" ; exit 1 }
print -r -- 'gquote: all passed'
