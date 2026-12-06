##
#: Strict mode for the com.user.publicnet pf anchor. See
#: launchers/pf/com.user.publicnet.strict for what it trusts, and
#: launchers/pf/install.org for installing both rulesets.
##
typeset -g publicnet_pf_anchor='com.user.publicnet'
typeset -g publicnet_pf_normal_file='/etc/pf.anchors/com.user.publicnet'
typeset -g publicnet_pf_strict_file='/etc/pf.anchors/com.user.publicnet.strict'
##
function publicnet-strict {
    : "usage: publicnet-strict on|off|status
Switch the publicnet pf anchor to strict mode (untrusted Wi-Fi) or back."
    #: `on' loads /etc/pf.anchors/com.user.publicnet.strict into the anchor,
    #: `off' loads the normal /etc/pf.anchors/com.user.publicnet, and `status'
    #: reports which one pf is enforcing. All three need root, because pfctl
    #: cannot read the loaded rules without it; each runs ONE `sudo -kA'.
    #:
    #: Strict mode lasts until `off', a reboot, or any change to /etc/pf.conf:
    #: the LaunchDaemon's boot script reloads pf.conf, which loads the normal
    #: anchor. So check `status' after toggling Internet Sharing or a macOS
    #: update if it matters.
    ##
    emulate -L zsh
    setopt LOCAL_OPTIONS PIPE_FAIL

    local action="${1:-status}"
    case "$action" in
        on)     h-publicnet-pf-load strict "$publicnet_pf_strict_file" ;;
        off)    h-publicnet-pf-load normal "$publicnet_pf_normal_file" ;;
        status) h-publicnet-pf-status ;;
        *)
            ecerr "usage: $0 on|off|status"
            return 2
            ;;
    esac
}

function h-publicnet-pf-mode {
    #: Print the mode that the loaded rules on stdin represent:
    #: strict, normal, empty, or unknown (rules from neither file).
    ##
    local rules
    rules="$(command cat)"
    if [[ -z "${rules//[[:space:]]/}" ]] ; then
        ec empty
    elif print -r -- "$rules" | command grep -qE '^pass in on bridge10[0-9] ' ; then
        ec strict
    elif print -r -- "$rules" | command grep -qE '^pass in inet from 10\.0\.0\.0/8 to 10\.0\.0\.0/8 ' ; then
        ec normal
    else
        ec unknown
    fi
}

function h-publicnet-pf-diagnostics {
    #: Drop pfctl's routine -f warning and blank lines from stdin; whatever
    #: is left is a real diagnostic. pfctl prints errors such as "unknown
    #: icmp6-type" and still exits 0, so its output is the only honest signal.
    ##
    command grep -viE 'could result in flushing|present in the main ruleset|see /etc/pf\.conf' \
        | command grep -vE '^[[:space:]]*$'
    return 0
}

function h-publicnet-pf-file-trusted-p {
    #: A file we load into pf must be root-owned and writable by nobody else,
    #: in a directory with the same property; otherwise anything running as
    #: this user could rewrite the firewall.
    ##
    local file="$1" target owner perm
    for target in "$file" "${file:h}" ; do
        if ! test -e "$target" ; then
            ecerr "publicnet-strict: missing ${target}; run launchers/pf/install-publicnet-pf.zsh"
            return 1
        fi
        owner="$(command stat -f '%Su' "$target")" @RET
        perm="$(command stat -f '%Lp' "$target")" @RET
        if [[ "$owner" != root ]] || (( (8#${perm} & 8#022) != 0 )) ; then
            ecerr "publicnet-strict: refusing ${target}: owner ${owner}, mode ${perm}; it must be root-owned and not group- or world-writable"
            return 1
        fi
    done
}

function h-publicnet-pf-load {
    #: Load FILE into the anchor and prove the result is MODE.
    #:
    #: Checked in three steps: the file parses with no diagnostics (as this
    #: user, pfctl -n needs no root), the load prints no diagnostics, and the
    #: anchor then holds exactly as many rules as the parse produced and they
    #: read as MODE. One `sudo -kA' runs both the load and the read-back.
    ##
    local mode="$1" file="$2"
    local anchor="$publicnet_pf_anchor"

    command -v pfctl >/dev/null || { ecerr "publicnet-strict: no pfctl here (macOS only)" ; return 1 }
    h-publicnet-pf-file-trusted-p "$file" @RET

    local parsed diag expected
    parsed="$(command pfctl -n -v -f "$file" 2>&1)"
    if (( $? != 0 )) ; then
        ecerr "publicnet-strict: ${file} does not parse:"$'\n'"${parsed}"
        return 1
    fi
    diag="$(print -r -- "$parsed" | h-publicnet-pf-diagnostics | command grep -vE '^(pass|block) |^[A-Za-z_0-9]+ = ')"
    if [[ -n "$diag" ]] ; then
        ecerr "publicnet-strict: ${file} has diagnostics; not loading it:"$'\n'"${diag}"
        return 1
    fi
    expected="$(print -r -- "$parsed" | command grep -cE '^(pass|block) ')"

    local out
    out="$(command sudo -kA /bin/sh -c '
        /sbin/pfctl -a "$1" -f "$2" 2>&1
        echo "@@rc=$?"
        echo "@@rules"
        /sbin/pfctl -a "$1" -s rules 2>/dev/null' sh "$anchor" "$file")"
    if (( $? != 0 )) || [[ "$out" != *'@@rules'* ]] ; then
        ecerr "publicnet-strict: sudo failed; nothing was loaded."
        return 1
    fi

    local load_out="${out%%@@rc=*}"
    local rc="${${out#*@@rc=}%%$'\n'*}"
    local rules="${out#*@@rules}"
    rules="${rules#$'\n'}"
    diag="$(print -r -- "$load_out" | h-publicnet-pf-diagnostics)"

    local count got
    count="$(print -r -- "$rules" | command grep -c .)"
    got="$(print -r -- "$rules" | h-publicnet-pf-mode)"

    if [[ "$rc" != 0 ]] || [[ -n "$diag" ]] || (( count != expected )) || [[ "$got" != "$mode" ]] ; then
        ecerr "publicnet-strict: load of ${file:t} did not verify (pfctl exit ${rc}, ${count} of ${expected} rules, mode ${got})."
        [[ -n "$diag" ]] && ecerr "$diag"
        ecerr "Restore normal mode with: publicnet-strict off   (escape hatch: sudo pfctl -d)"
        return 1
    fi
    ec "publicnet pf: ${mode} mode, ${count} rules verified in anchor ${anchor}."
    if [[ "$mode" == strict ]] ; then
        ec "Private sources now pass only on bridge100-102 and from the tailnet."
        ec "Lasts until 'publicnet-strict off', a reboot, or a change to /etc/pf.conf."
    fi
}

function h-publicnet-pf-status {
    #: Report the enforced mode. Needs root: pfctl reads loaded rules only
    #: through /dev/pf, which is root-only.
    ##
    local anchor="$publicnet_pf_anchor"
    command -v pfctl >/dev/null || { ecerr "publicnet-strict: no pfctl here (macOS only)" ; return 1 }

    local out
    out="$(command sudo -kA /bin/sh -c '
        /sbin/pfctl -s info 2>/dev/null | head -n 1
        echo "@@rules"
        /sbin/pfctl -a "$1" -s rules 2>/dev/null' sh "$anchor")"
    if (( $? != 0 )) || [[ "$out" != *'@@rules'* ]] ; then
        ecerr "publicnet-strict: status needs root, and sudo failed."
        return 1
    fi
    local info="${out%%@@rules*}"
    info="${info%$'\n'}"
    local rules="${out#*@@rules}"
    rules="${rules#$'\n'}"

    local mode count
    mode="$(print -r -- "$rules" | h-publicnet-pf-mode)"
    count="$(print -r -- "$rules" | command grep -c .)"
    ec "pf:          ${info:-unknown}"
    ec "mode:        ${mode} (${count} rules in anchor ${anchor})"
    if test -e "$publicnet_pf_strict_file" ; then
        ec "strict file: ${publicnet_pf_strict_file}"
    else
        ec "strict file: not installed; run launchers/pf/install-publicnet-pf.zsh"
    fi
}
