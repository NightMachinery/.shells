##
function batteries {
    : "usage: batteries [--local | --host HOST ...] [--json] [--watch SECONDS]
Tailnet battery dashboard, with shared peripherals deduplicated by address."
    local root="${NIGHTDIR}"
    local no_color="${NO_COLOR+x}"
    ensure-cmd python3 @RET

    local color=never
    if [[ -z "${no_color}" ]] && isColorTty ; then
        color=always
    fi
    command python3 "${root}/python/batteries.py" --color="${color}" "$@"
}
alias bb='batteries'

function controller-batteries-8bitdo {
    : "usage: controller-batteries-8bitdo [--json]
Battery of the 8BitDo controllers on this Mac. The pad must be in D-input mode.
Exits 1 when no controller gives a reading."
    batteries --controllers-8bitdo "$@"
}
##
