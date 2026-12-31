#!/usr/bin/env zsh
# Which ticks of the keep-blank loop run a full display-black-on, the one part
# that leaks WindowServer ports. No real display, redis or Hammerspoon is used.
(
    unsetopt errexit
    zmodload zsh/datetime || exit 1
    local dir
    dir="$(command mktemp -d "${TMPDIR:-/tmp}/display-black-loop.XXXXXX")" || exit 1
    trap 'command rm -rf -- "$dir"' EXIT

    function ensure-dep-brightness { return 0 ; }
    function display_black_saved_get { command cat -- "$dir/saved" 2>/dev/null ; }
    function h-hammerspoon-eval {
        #: The Lua carries the caller's lists; log them to see what is held.
        print -r -- "${${(M)${(f)1}:#*in ipairs\(\{*}//[^0-9,]/}" >> "$dir/held"
        [[ -e "$dir/hs-down" ]] && return 69
        command cat -- "$dir/sig"
    }
    function display-black-on {
        print -r -- "$tick" >> "$dir/full"
        print -r -- 'row' > "$dir/saved"
        h_display_black_touched=("${touched_now[@]}")
        [[ ! -e "$dir/on-fails" ]]
    }
    #: Runs before each following tick; `at' maps a tick to what changes there.
    function sleep {
        (( ++tick > ticks )) && exit 0
        eval "${at[$tick]}"
    }

    function expect {
        local label="$1" want="$2" ; shift 2
        local -i tick=1
        local -A at=("$@")
        command rm -f -- "$dir"/*(N)
        print -r -- '1 1:A' > "$dir/sig"
        ( eval "${at[0]}" ; h-display-black-loop 5 all ) >/dev/null 2>&1
        local got="${(j: :)${(f)"$(<"$dir/full")"}}"
        if [[ "$got" != "$want" ]] ; then
            print -ru2 -- "FAIL: ${label}: full passes at ticks '${got}', expected '${want}'"
            exit 1
        fi
    }

    local -i ticks=6
    local -a touched_now=($'1\tbuilt-in')
    local display_black_full_s=60
    expect 'built-in only: once' '1'
    [[ "$(command tail -n 1 "$dir/held")" == *1* ]] || { print -ru2 -- 'FAIL: built-in panel not held' ; exit 1 ; }
    expect 'levels restored behind the loop' '1 4' 4 'command rm "$dir/saved"'
    expect 'display plugged in' '1 3' 3 'print -r -- "1 1:A 2:B" > "$dir/sig"'
    expect 'Hammerspoon down, within the period' '1' 0 'touch "$dir/hs-down"'
    expect 'Hammerspoon back after a down start' '1 4' 0 'touch "$dir/hs-down"' 4 'command rm "$dir/hs-down"'

    #: With no period to wait for, exactly the cases the quick check cannot
    #: vouch for repeat.
    display_black_full_s=0
    expect 'built-in only, period over: still once' '1'
    expect 'Hammerspoon down, period over' '1 2 3 4 5 6' 0 'touch "$dir/hs-down"'
    expect 'failed pass, period over' '1 2 3 4 5 6' 0 'touch "$dir/on-fails"'
    touched_now=($'1\tbuilt-in' $'2\texternal')
    expect 'external panel, period over' '1 2 3 4 5 6'
    display_black_full_s=60
    expect 'external panel, within the period' '1'

    print -r -- 'display-black-loop: ok'
)
