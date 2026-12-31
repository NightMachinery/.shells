function h-cron-disabled-path {
	: "usage: h-cron-disabled-path <user>
Prints where crondisable keeps <user>'s crontab, creating the private directory."
	#: Not a fixed name in /tmp: anyone could pre-create it or plant a symlink
	#: there, and cronenable would install whatever crontab it found. A random
	#: mktemp name would not do either, since cronenable must find the file
	#: again, so it lives in a 0700 directory of our own.
	local user="${1:?}"
	local dir="${HOME}/.local/state/night/cron-disabled"

	command mkdir -p -m 700 -- "${dir}" || return $?
	command chmod 700 "${dir}" || return $?
	print -r -- "${dir}/${user}.cron"
}
crondisable() {
	local user="${1:-$(whoami)}"
	local cronpath
	cronpath="$(h-cron-disabled-path "$user")" || return $?
	test -e "$cronpath" && {
		ecerr "There is already a disabled crontab at $cronpath. Remove that manually if you want to proceed."
		return 1
	}
	crontab -l -u $user > "$cronpath" || return $?
	crontab -r -u $user
}
cronenable() {
	local user="${1:-$(whoami)}"
	local cronpath
	cronpath="$(h-cron-disabled-path "$user")" || return $?
	test -e "$cronpath" || {
		ecerr "No disabled cron at $cronpath"
		return 1
	}
	crontab -u $user "$cronpath"
	mv "$cronpath" "${cronpath}.bak"
}
##
#: * @alt [[https://www.hammerspoon.org/docs/hs.audiodevice.html][Hammerspoon docs: hs.audiodevice]]

function volume-mute-p-hs {
  local what="${volume_what:-output}"

  local whatC="$what"
  whatC[1]="${whatC[1]:u}"

  local res
  res="$(revaldbg hammerspoon -c "hs.audiodevice.default${whatC}Device():${what}Muted()")" @TRET
  dact typ res

  if [[ "$res" == true ]] ; then
    return 0
  else
    return 1
  fi
}

function volume-get-hs {
  local what="${volume_what:-output}"

  local whatC="$what"
  whatC[1]="${whatC[1]:u}"

  revaldbg hammerspoon -c "hs.audiodevice.default${whatC}Device():${what}Volume()"
}

function volume-mute-hs {
  local v="${volume_what_v:-true}"

  local what="${volume_what:-output}"

  local whatC="$what"
  whatC[1]="${whatC[1]:u}"

  if [[ "$(revaldbg hammerspoon -c "hs.audiodevice.default${whatC}Device():set${whatC}Muted($v)")" == true ]] ; then
    return 0
  else
    return 1
  fi
}
aliasfn volume-unmute-hs volume_what_v=false volume-mute-hs

function volume-mute-toggle-hs {
  if volume-mute-p-hs ; then
    volume-unmute-hs
  else
    volume-mute-hs
  fi
}

function volume-inc-hs {
  local amount="${1:-5}"
  local what="${volume_what:-output}"

  local whatC="$what"
  whatC[1]="${whatC[1]:u}"

  revaldbg hammerspoon -c "volumeInc(${amount}, hs.audiodevice.default${whatC}Device())"
}

function volume-dec-hs {
    local amount="${1:-5}"

    volume-inc-hs $((amount*-1))
}

function volume-mute-p {
  local what="${volume_what:-output}"

  if isDarwin ; then
    if [[ "$what" == input ]] ; then
        local vol
        vol="$(volume-get)" @TRET

        if (( vol == 0 )) ; then
            return 0
        else
            return 1
        fi
    else
        local res
        res="$(osascript -e "output muted of (get volume settings)")" @TRET
        if [[ "$res" == true ]] ; then
          return 0
        else
          return 1
        fi
    fi
  else
    @NA
  fi
}

function volume-mute {
  local what="${volume_what:-output}"

  if isDarwin ; then
    if [[ "$what" == input ]] ; then
      local vol
      vol="$(volume-get)" @TRET
      input_volume_cached_set "$vol" @STRUE

      volume-set 0
    else
      osascript -e "set volume with ${what} muted"
    fi
  else
    @NA
  fi
}

redis-defvar input_volume_cached
function volume-unmute {
  local what="${volume_what:-output}"

  if isDarwin ; then
    if [[ "$what" == input ]] ; then
      volume-set "${$(input_volume_cached_get):-75}"
    else
      osascript -e "set volume without ${what} muted"
    fi
  else
    @NA
  fi
}

#: Mute state is one fact per device class, so everything that reports it uses
#: the same id and the band gets rewritten rather than stacked. Suffixed by
#: `what', or muting the mic would overwrite the speakers' band.
#:
#: Deliberately not the "volume" id that the level indicator uses on the
#: Hammerspoon side (window-media-bindings.lua), so a mute message and a
#: "vol: N" message can be on screen at the same time.
typeset -g volume_mute_alert_id_prefix='volume-mute-'

function volume-mute-toggle {
  local what="${volume_what:-output}"

  local alert_dur=0.5
  #: `local', not a prefix assignment: the alert goes out through awaysh-fast,
  #: whose subshell inherits the enclosing scope. Same reason as alert_dur.
  local alert_id="${volume_mute_alert_id_prefix}${what}"

  if volume-mute-p ; then
    volume-unmute

    awaysh-fast alert "$what volume UNMUTED"
  else
    volume-mute

    awaysh-fast alert "$what volume muted"
  fi
}

function input-volume-mute-toggle {
    : "toggles the default mic's mute; a mic with no mute control (an iPhone) is soft-muted"
    #: See [agfi:audio-input-soft-mute].
    #: @duplicateCode/41f14dff47c97b495877bd43aa221281: hyper+F5 does the plain
    #: toggle in Lua (inputMuteToggle in hammerspoon/core/window-media-bindings.lua)
    #: and sends only the soft-mute cases here. Keep the band text, id and time
    #: the same on both sides.
    {
      ##
      # with-input-volume volume-mute-toggle @TRET
      ##
      if audio-input-soft-mute-p ; then
        audio-input-soft-unmute @TRET
      elif audio-input-mute-control-p ; then
        with-input-volume volume-mute-toggle-hs @TRET
      else
        audio-input-soft-mute @TRET
      fi
      ##
    } always {
      local alert_dur=2
      #: The same fact [agfi:volume-mute-toggle] reports, from a second entry
      #: point, so it shares that id rather than opening a band of its own.
      local alert_id="${volume_mute_alert_id_prefix}input"
      ##
      if audio-input-soft-mute-p ; then
        #: A soft mute only moves the system default; see [agfi:audio-input-soft-mute].
        alert_dur=3
        alert "input muted; apps that picked the iPhone mic still hear it"
      elif with-input-volume volume-mute-p-hs  ; then
        alert "input muted"
      else
        alert "INPUT UNMUTED"
      fi
      awaysh-fast menubar-refresh
      ##
      # awaysh-fast alert "input-volume: $(with-input-volume volume-get)"
    }
}
aliasfn microphone-mute-toggle input-volume-mute-toggle

function volget {
  : "0-100"

  local what="${volume_what:-output}"

  if isDarwin ; then
	  osascript -e "set ovol to ${what} volume of (get volume settings)"
  else
    @NA
  fi
}

function volset {
	: "0-100"

    local v="${1}"
    assert-args v @RET
    local what="${volume_what:-output}"

    if isDarwin ; then
        osascript -e "set volume ${what} volume $v"

        # alert_dur=0.5 awaysh-fast alert "${what}-volume: $(volume-get)"
        # notif-kitty "${what}-volume" "$(volume-get)"
    else
        @NA
    fi
}
aliasfn setv volset
aliasfn set-volume volset
aliasfn volume-set volset
aliasfn get-volume volget
aliasfn volume-get volget
aliasfn getv volget
aliasfn with-input-volume volume_what=input

function volume-inc {
  local amount="${1:-5}"

  local vol
  vol="$(volume-get)" @TRET
  reval-ec volume-set $(( vol+amount ))
}

function volume-dec {
  local amount="${1:-5}"

  volume-inc $((amount*-1))
}
##
#: * Mute state of a SPECIFIC output device
#:
#: macOS mute is per-device and persistent, so [agfi:volume-mute-p] -- which
#: asks osascript about the current DEFAULT output -- cannot say whether the
#: laptop speakers are muted while you are on headphones. These can.
#:
#: <device> is `builtin', a device UID, or an exact device name. `builtin'
#: resolves by the UID `BuiltInSpeakerDevice' first and by a Built-in transport
#: scan second, never by name: the name is model dependent ("MacBook Air
#: Speakers", "MacBook Pro Speakers", ...).
#:
#: EXIT STATUS OF THE PREDICATES IS THREE-VALUED: 0 muted, 1 NOT muted, 2 could
#: not tell -- no backend reachable, no such device, or a device with no mute
#: control at all (a DisplayPort monitor has none). A bare
#: `if volume-mute-internal-p' therefore reads 2 as "not muted"; callers that
#: must distinguish have to inspect $? themselves. The alternative -- folding
#: unknown into 1 -- would let a guard silently conclude the speakers are live
#: when it has no idea.
#:
#: There is no system_profiler backend here, and there cannot be: SPAudioDataType
#: reports name, manufacturer, transport and which device is default, and no mute
#: field at all. That is why the Hammerspoon-free backend is CoreAudio.
#: See [[file:~/scripts/docs/audio-device-mute.md]].
##
typeset -g volume_mute_device_unknown=2

#: ** Backends
#:
#: Each echoes one word -- true, false, nodevice, or nomute -- and fails ONLY
#: when the backend itself could not run. That split is what lets the gateway
#: fall through on "no backend" while treating "no such device" as the answer it
#: is, without asking the same question twice.

function h-volume-mute-device-get-hs {
    : "<device> -> true|false|nodevice|nomute; fails iff Hammerspoon is unreachable"
    #: Fast (~10ms warm): IPC to the already-running Hammerspoon instance.
    #: A NAMED Lua function, not an inline expression: `hammerspoon -c' hangs on
    #: payloads of a few hundred characters and takes the ipc port down with it.
    #: See hammerspoon/core/audio-devices.lua.
    h-hammerspoon-eval "return audioDeviceMutedGet([[${1}]])" 2>/dev/null
}

function h-volume-mute-device-set-hs {
    : "<device> <true|false> -> the state AFTER the write, or nodevice|nomute"
    h-hammerspoon-eval "return audioDeviceMutedSet([[${1}]], ${2})" 2>/dev/null
}

#: Slower than the Hammerspoon path (a fresh process), but it needs nothing
#: running. The FIRST call after an edit compiles via scriptisto and takes
#: seconds; every call after that is cached.
function h-volume-mute-device-swift {
    : "runs audio_device_mute.swift, translating its exit codes into the words"
    local res retcode=0
    res="$(audio_device_mute.swift "$@" 2>/dev/null)" || retcode=$?

    case "$retcode" in
        0) ec "$res" ;;
        3) ec nodevice ;;
        4) ec nomute ;;
        *) return "$retcode" ;;
    esac
}
aliasfn h-volume-mute-device-get-swift h-volume-mute-device-swift get
aliasfn h-volume-mute-device-set-swift h-volume-mute-device-swift set

function h-volume-mute-device-status {
    : "maps a backend's word to this family's 0-muted/1-not/2-unknown status"
    local res="${1}" ctx="${2}"
    #: Blame the public function, not this helper: the caller is what the user
    #: typed and what they can act on.
    local me="${funcstack[2]:-$0}"

    case "$res" in
        true)  return 0 ;;
        false) return 1 ;;
        nodevice)
            ecerr "${me}: no such output device: ${ctx}"
            return $volume_mute_device_unknown ;;
        nomute)
            ecerr "${me}: ${ctx} has no mute control."
            return $volume_mute_device_unknown ;;
        *)
            ecerr "${me}: unexpected answer for ${ctx}: ${res:-<empty>}"
            return $volume_mute_device_unknown ;;
    esac
}

#: ** Predicates

function volume-mute-device-p-hs {
    : "returns 0 muted, 1 not muted, 2 unknown, for <device>, via Hammerspoon"
    @darwinOnly

    local device="${1}"
    assert-args device @RET

    local res
    res="$(h-volume-mute-device-get-hs "$device")" || {
        ecerr "$0: could not reach Hammerspoon."
        return $volume_mute_device_unknown
    }

    h-volume-mute-device-status "$res" "$device"
}

function volume-mute-device-p-swift {
    : "returns 0 muted, 1 not muted, 2 unknown, for <device>, via CoreAudio"
    @darwinOnly

    local device="${1}"
    assert-args device @RET

    local res
    res="$(h-volume-mute-device-get-swift "$device")" || {
        ecerr "$0: audio_device_mute.swift could not run."
        return $volume_mute_device_unknown
    }

    h-volume-mute-device-status "$res" "$device"
}

function volume-mute-device-p {
    : "returns 0 muted, 1 not muted, 2 unknown, for <device>

Gateway: the fast Hammerspoon helper, falling back to the CoreAudio one. Only an
UNREACHABLE backend falls through; 'no such device' and 'no mute control' are
answers, and retrying them on the second backend would just pay for the same no
twice."
    @darwinOnly

    local device="${1}"
    assert-args device @RET

    local res
    res="$(h-volume-mute-device-get-hs "$device")" || {
        ecgray "$0: Hammerspoon unreachable, falling back to CoreAudio."
        res="$(h-volume-mute-device-get-swift "$device")" || {
            ecerr "$0: no working backend for ${device}."
            return $volume_mute_device_unknown
        }
    }

    h-volume-mute-device-status "$res" "$device"
}
aliasfn volume-mute-device-is volume-mute-device-p

#: ** Setters

function volume-mute-device {
    : "mute <device>; set volume_what_v=false to unmute. Returns 2 if unknown.

Reports on the state AFTER the write rather than on the request being accepted:
a device that ignores a mute ignores an unmute too, and calling that success is
exactly the failure [agfi:h-audio-guard-mute] exists to work around."
    @darwinOnly

    local device="${1}"
    assert-args device @RET
    local v="${volume_what_v:-true}"

    local res
    res="$(h-volume-mute-device-set-hs "$device" "$v")" || {
        ecgray "$0: Hammerspoon unreachable, falling back to CoreAudio."
        res="$(h-volume-mute-device-set-swift "$device" "$v")" || {
            ecerr "$0: no working backend for ${device}."
            return $volume_mute_device_unknown
        }
    }

    h-volume-mute-device-status "$res" "$device"
    local now=$?

    if (( now == volume_mute_device_unknown )) ; then
        return $volume_mute_device_unknown
    elif [[ "$v" == true ]] && (( now == 0 )) ; then
        return 0
    elif [[ "$v" != true ]] && (( now == 1 )) ; then
        return 0
    fi

    ecerr "$0: ${device} ignored the request to set muted=${v}."
    return 1
}
aliasfn volume-unmute-device volume_what_v=false volume-mute-device

function volume-mute-device-toggle {
    : "flip <device>'s mute; refuses to guess when the state is unknown"
    local device="${1}"
    assert-args device @RET

    volume-mute-device-p "$device"
    local state=$?

    if (( state == volume_mute_device_unknown )) ; then
        ecerr "$0: cannot toggle ${device}: its mute state is unknown."
        return $volume_mute_device_unknown
    elif (( state == 0 )) ; then
        volume-unmute-device "$device"
    else
        volume-mute-device "$device"
    fi
}
##
#: ** The built-in speakers, whether or not they are the current output

function volume-mute-internal-p {
    : "returns 0 iff the INTERNAL laptop speakers are muted; 2 if it cannot tell

Not [agfi:volume-mute-p], which answers for whichever device is default right
now."
    volume-mute-device-p builtin
}
aliasfn volume-mute-internal-is volume-mute-internal-p
aliasfn volume-mute-internal-p-hs volume-mute-device-p-hs builtin
aliasfn volume-mute-internal-p-swift volume-mute-device-p-swift builtin

function volume-mute-internal {
    : "mute the INTERNAL laptop speakers, leaving the default output alone"
    volume-mute-device builtin
}

function volume-unmute-internal {
    : "unmute the INTERNAL laptop speakers, leaving the default output alone"
    volume-unmute-device builtin
}

function volume-mute-internal-toggle {
    volume-mute-device-toggle builtin
    local retcode=$?

    local alert_dur=0.5
    #: The same fact [agfi:volume-mute-toggle] reports, for a second device, so
    #: it shares that id prefix rather than opening a band of its own -- and is
    #: suffixed, or muting the speakers would overwrite the output band.
    local alert_id="${volume_mute_alert_id_prefix}internal"

    if (( retcode == volume_mute_device_unknown )) ; then
        awaysh-fast alert "internal speakers: mute state UNKNOWN"
    elif volume-mute-internal-p ; then
        awaysh-fast alert "internal speakers muted"
    else
        awaysh-fast alert "internal speakers UNMUTED"
    fi

    return $retcode
}
##
function mute-external_() {
	: "You probably want to use mute-external which calls this in a loop.
Usage: mute-external_ [<headphone-volume-from-100>=1]"
	: "Note that headphones-is takes ~10ms via Hammerspoon (~200ms if it falls back to system_profiler)"

	{
		local lev="${1:-1}"
		if headphones-is ; then
			volset "$lev"
		else
			volset 0
			display-gray-on
		fi
	}
}
function mute-external() {
	local lev="${1:-1}"

	{ lo_s=0 loop mute-external_ "$lev" }  always { volset 0 }
}
##
function resetdns-darwin() {
	sudo dscacheutil -flushcache
}
##
function logout() {
	# @darwinonly
	logout-darwin "$@"
}
function logout-darwin() {
	sudo launchctl bootout user/$(id -u "${1:$(whoami)}")
}
function logout-darwin2() {
	osascript -e 'tell application \"System Events\" to log out'
}
##
function screen-gamma-set-dur {
	#: @darwinonly, see https://stackoverflow.com/questions/3552037/how-to-programmatically-invert-screen-colors-in-linux
    #: @alt [[https://www.hammerspoon.org/docs/hs.screen.html#setGamma]]
    #: @alt `hammerspoon -c "hs.screen.setInvertedPolarity(true)"`
    ##
	local dur="${1:-3}" # duration in seconds
	local t1="${2:-1}"
	local t2="${3:-0}"

	invert_darwin.c "$dur" "$t1" "$t2"
}
aliasfn screen-invert-dur screen-gamma-set-dur
### @darwinonly
#: * @alt [[https://www.hammerspoon.org/docs/hs.screen.html#setForceToGray]]
#: ** https://github.com/Hammerspoon/hammerspoon/issues/3329
#: * [[https://github.com/rkbhochalya/grayscale-mode][rkbhochalya/grayscale-mode: A macOS menu bar app that gives you more control over Grayscale Mode.]]
function display-gray-toggle-v1 {
  screen_color_filter_color=gray screen_color_filter_enable_p='toggle' screen_color_filter.py
}

function display-gray-on-v1 {
  screen_color_filter_color=gray screen_color_filter_enable_p='y' screen_color_filter.py
}

function display-gray-off-v1 {
  screen_color_filter_color=gray screen_color_filter_enable_p='n' screen_color_filter.py
}

function display-gray-is-v1 {
  screen_color_filter_color=gray screen_color_filter_enable_p='return' screen_color_filter.py
}

function display-gray-is-v0 {
	[[ "$(gray_darwin.c s)" == "Grayscale is now: 1" ]]
}

function display-gray-toggle-v0 {
	gray_darwin.c
}

function display-gray-off-v0 {
    #: no longer works
	gray_darwin.c n
}

function display-gray-on-v0 {
    #: no longer works
	gray_darwin.c y
}
##
SCREEN_GRAY_MARKER='SCREEN_GRAY_MARKER'
function display-gray-is {
    sout pgrep "$SCREEN_GRAY_MARKER"
}

function display-gray-toggle {
    if display-gray-is ; then
        display-gray-off
    else
        display-gray-on
    fi
}

function display-gray-off {
    kill-marker "$SCREEN_GRAY_MARKER" || true
}

function display-gray-on {
    display-gray-is && return 0

    awaysh-bnamed "$SCREEN_GRAY_MARKER" screen-gamma-set-dur 99999999 0.4 1
}
##
#: Brightness is split into per-backend helpers plus gateways, because no single
#: API covers every panel:
#:   internal  nriley `brightness`, IOKit. Built-in panels only; it cannot even
#:             read an external one ("unable to get brightness of display 0x2").
#:   ddc       `m1ddc`, DDC/CI over USB-C/DP-Alt-Mode. External panels only,
#:             Apple Silicon only.
#: The public API stays on the 0..1 float scale; the DDC 0..100 luminance scale
#: is an implementation detail of the `-ddc` helpers.
##
brightness_ddc_max="${brightness_ddc_max:-100}"
#: Denominator for the 0..1 <-> luminance conversion. m1ddc can report a panel's
#: own `max luminance`, but that is an extra DDC round trip on every single call
#: and virtually every monitor answers 100. See [agfi:brightness-ddc-max] to
#: check yours, and pin this variable if it differs.

brightness_ddc_retries="${brightness_ddc_retries:-3}"
#: How many times [agfi:brightness-get-ddc] will re-read a luminance that came
#: back out of range. See the comment there.

function brightness-displays-internal {
    : "Every display, as CoreGraphics sees it.
Output (TSV): index, main|-, built-in|external, CGDirectDisplayID (decimal)"
    # @darwinOnly
    ##
    assert isDarwin @MRET
    #: Like [agfi:brightness-displays-ddc], no auto-install on this hot path. A
    #: missing tool used to fail only inside the detached blackout job, whose
    #: output nobody sees. Blackouts install it first
    #: ([agfi:h-display-black-loop]); otherwise run [agfi:ensure-dep-brightness].
    assert isdefined-cmd brightness @MRET

    #: `brightness` exits 0 even when it cannot read a display, and writes that
    #: complaint to stderr; the listing on stdout is still good. Its per-display
    #: value lines carry no ", ID 0x", so the regex skips them.
    local out
    out="$(command brightness -l 2>/dev/null)" @TRET

    local line kind main
    for line in "${(@f)out}" ; do
        [[ "$line" =~ '^display ([0-9]+): (.*), ID 0x([0-9a-fA-F]+)$' ]] || continue

        if [[ "$match[2]" == *built-in* ]] ; then
            kind=built-in
        else
            kind=external
        fi

        if [[ "$match[2]" == *main* ]] ; then
            main=main
        else
            main='-'
        fi

        printf '%s\t%s\t%s\t%s\n' "$match[1]" "$main" "$kind" "$((16#$match[3]))"
    done
}

function brightness-displays-ddc {
    : "DDC/CI-capable displays.
Output (TSV): m1ddc display number, CGDirectDisplayID (decimal), product name,
display UUID"
    # @darwinOnly @appleSiliconOnly
    ##
    assert isAppleSilicon @MRET
    #: Deliberately does NOT auto-install: this runs on every brightness key
    #: repeat and on [agfi:brightness-auto-loop]'s 3s cycle. Use
    #: [agfi:ensure-dep-m1ddc] to install it.
    assert isdefined-cmd m1ddc @MRET

    local out
    out="$(command m1ddc display list detailed 2>/dev/null)" @TRET

    #: The UUID is the one identity that survives a renumbering: the
    #: CGDirectDisplayID is not stable across hotplug here, while "System
    #: UUID" is CGDisplayCreateUUIDFromDisplayID, the same value
    #: `hs.screen:getUUID()' returns, so both sides can key on it.
    local line n='' name='' id='' uuid=''
    for line in "${(@f)out}" ; do
        if [[ "$line" =~ '^\[([0-9]+)\] (.*) \(' ]] ; then
            #: A new record starts; flush the previous one.
            [[ -n "$n" && -n "$id" ]] && printf '%s\t%s\t%s\t%s\n' "$n" "$id" "$name" "${uuid:--}"

            n="$match[1]" name="$match[2]" id='' uuid=''
        elif [[ "$line" =~ '^[[:space:]]*-[[:space:]]*Display ID:[[:space:]]+([0-9]+)' ]] ; then
            id="$match[1]"
        elif [[ "$line" =~ '^[[:space:]]*-[[:space:]]*System UUID:[[:space:]]+([-0-9A-Fa-f]+)' ]] ; then
            uuid="$match[1]"
        fi
    done
    [[ -n "$n" && -n "$id" ]] && printf '%s\t%s\t%s\t%s\n' "$n" "$id" "$name" "${uuid:--}"

    return 0
}

function brightness-displays {
    : "Every display with the backend that can drive its brightness.
Output (TSV): index, backend (internal|ddc|none), backend-local id, main|-,
built-in|external, name, CGDirectDisplayID, display UUID (\`-' if unknown)

The two backends number displays differently, so they are joined on the
CGDirectDisplayID: \`brightness -l\` prints it as 'ID 0x2', m1ddc as
'Display ID: 2'. The UUID comes from m1ddc's listing, which covers the
built-in panel too, so it is \`-' only without m1ddc."
    # @darwinOnly
    ##
    assert isDarwin @MRET

    local internal
    internal="$(brightness-displays-internal)" @TRET

    #: DDC is optional. Intel, no m1ddc, or no DDC-capable panel all just mean
    #: the external displays end up with backend `none`.
    local ddc
    ddc="$(brightness-displays-ddc 2>/dev/null)" || ddc=''

    local line dline backend local_id name uuid
    local -a f d
    for line in "${(@f)internal}" ; do
        [[ -n "$line" ]] || continue
        f=("${(@ps:\t:)line}")
        #: f: 1 index  2 main|-  3 built-in|external  4 display-id

        backend=none local_id='' name='' uuid='-'
        for dline in "${(@f)ddc}" ; do
            [[ -n "$dline" ]] || continue
            d=("${(@ps:\t:)dline}")
            #: d: 1 m1ddc number  2 display-id  3 name  4 uuid

            if [[ "$d[2]" == "$f[4]" ]] ; then
                uuid="${d[4]:--}"
                #: m1ddc lists the built-in panel as well, but cannot drive
                #: it; only an external one gets the ddc backend.
                [[ "$f[3]" == built-in ]] || backend=ddc local_id="$d[1]" name="$d[3]"
                break
            fi
        done

        if [[ "$f[3]" == built-in ]] ; then
            backend=internal local_id="$f[1]" name='Built-in'
        else
            : ${name:='External'}
        fi

        #: The display id is carried through as field 7: it is what
        #: `hs.screen:id()` returns, so [agfi:h-display-black-gamma] can find
        #: the same screen without re-deriving anything. The UUID goes last,
        #: so every consumer indexing fields 1-7 is unaffected.
        printf '%s\t%s\t%s\t%s\t%s\t%s\t%s\t%s\n' "$f[1]" "$backend" "$local_id" "$f[2]" "$f[3]" "$name" "$f[4]" "$uuid"
    done
}

function h-brightness-select {
    : "usage: h-brightness-select [<selector>]
Resolves a selector to the matching [agfi:brightness-displays] lines.

  main       (default)  the display macOS considers main: the menu-bar one
  primary               the same; Hammerspoon's name for it
  all                   every display
  internal, built-in    built-in panel(s)
  external, ddc         external panel(s)
  id:<n>                by CGDirectDisplayID, i.e. \`hs.screen:id()\`
  uuid:<U>              by display UUID, i.e. \`hs.screen:getUUID()\`
  <integer>             index, as listed by [agfi:brightness-displays]
  <anything else>       regex, matched against the display name"
    ##
    local sel="${1:-${brightness_display:-main}}"

    local all
    all="$(brightness-displays)" @TRET

    local line
    local -a f out=()
    for line in "${(@f)all}" ; do
        [[ -n "$line" ]] || continue
        f=("${(@ps:\t:)line}")
        #: f: 1 index  2 backend  3 local-id  4 main|-  5 built-in|external  6 name  7 display-id  8 uuid

        #: Mind the name clash: zsh's `main' is the menu-bar display, which
        #: Hammerspoon calls *primary*; Hammerspoon's `mainScreen()' is the
        #: focused window's screen. Hammerspoon therefore never sends `main':
        #: it resolves the screen it means and sends `id:<n>'.
        case "$sel" in
            all) out+=("$line") ;;
            main|primary) [[ "$f[4]" == main ]] && out+=("$line") ;;
            id:<->) [[ "$f[7]" == "${sel#id:}" ]] && out+=("$line") ;;
            uuid:?*) [[ "${(U)f[8]}" == "${(U)sel#uuid:}" ]] && out+=("$line") ;;
            internal|built-in) [[ "$f[5]" == built-in ]] && out+=("$line") ;;
            external|ddc) [[ "$f[5]" == external ]] && out+=("$line") ;;
            #: A bare integer is an index; anything else is a name regex.
            <->) [[ "$f[1]" == "$sel" ]] && out+=("$line") ;;
            *) [[ "$f[6]" =~ "$sel" ]] && out+=("$line") ;;
        esac
    done

    if (( ! $#out )) ; then
        ecerr "$0: no display matched selector $(gquote-sq "$sel")"
        return 1
    fi

    printf '%s\n' "$out[@]"
}

function h-display-level-dispatch {
    : "usage: h-display-level-dispatch <family> <selector> <get|set|inc> [<value>]
Runs <family>-<op>-<backend> once per selected display, so each panel is driven
through whichever API can actually reach it.

\`family' is brightness or contrast. The two do not cover the same hardware:
IOKit exposes no contrast at all, so a built-in panel has a brightness backend
and no contrast one. Rather than keep a table of which family reaches which
backend, the leaf is looked up by name -- absent means unsupported, and the day
a \`contrast-set-internal' exists it starts working with no change here."
    ##
    local family="$1" sel="$2" op="$3" ; shift 3
    assert-args family sel op @RET

    local lines
    lines="$(h-brightness-select "$sel")" @TRET

    #: Every reading handed back while nothing is blanked is also remembered as
    #: that display's last-good level, which is what a blackout restore falls
    #: back to when its own reading was lost. "Nothing is blanked" is checked
    #: once, and coarsely: during any blackout no reading is remembered at all,
    #: since a floored panel reads back as its floor.
    local note_p=''
    if [[ "$op" == get ]] && ! display-black-p 2>/dev/null ; then
        note_p=y
    fi

    local line fn out ret=0
    local -a f
    for line in "${(@f)lines}" ; do
        [[ -n "$line" ]] || continue
        f=("${(@ps:\t:)line}")
        #: f: 1 index  2 backend  3 local-id  4 main|-  5 built-in|external  6 name  7 display-id  8 uuid

        if [[ "$f[2]" == none ]] ; then
            ecerr "$0: display $f[1] ($f[6]) has no brightness backend; for an external panel on Apple Silicon, run: ensure-dep-m1ddc"
            ret=1
            continue
        fi

        fn="${family}-${op}-$f[2]"
        if (( ! ${+functions[$fn]} )) ; then
            local hint=''
            [[ "$family" == contrast ]] && hint='; contrast is DDC-only, so it needs a panel reachable over DDC'
            ecerr "$0: display $f[1] ($f[6]) has no ${family} support on backend $f[2] (no ${fn})${hint}"
            ret=1
            continue
        fi

        #: get takes just the id; set and inc take a value first.
        if test -n "$note_p" ; then
            out="$("$fn" "$@" "$f[3]")" || { ret=$? ; continue }
            ec "$out"
            h-display-level-last-good-note "$f[8]" "$family" "$out"
        else
            "$fn" "$@" "$f[3]" || ret=$?
        fi
    done

    return $ret
}

function h-brightness-dispatch {
    : "usage: h-brightness-dispatch <selector> <get|set|inc> [<value>]
The brightness family of [agfi:h-display-level-dispatch]."
    ##
    h-display-level-dispatch brightness "$@"
}
##
function brightness-get-internal {
    : "usage: brightness-get-internal [<display-index>]"
    # @darwinOnly
    ##
    local i="${1:-0}"

    if isDarwin ; then
        local out
        out="$(command brightness -l 2>/dev/null)" @TRET

        if [[ "$out" =~ "display ${i}: brightness (\S+)" ]] ; then
            ec "$match[1]"
        else
            ecerr "$0: could not read the brightness of display ${i}"
            return 1
        fi
    else
        @NA
    fi
}

function brightness-set-internal {
    : "usage: brightness-set-internal <0..1> [<display-index>]"
    # @darwinOnly
    ##
    local v="$1" i="${2:-0}"
    assert-args v @RET

    if isDarwin ; then
        command brightness -d "$i" "$v"
    else
        @NA
    fi
}

function brightness-inc-internal {
    : "usage: brightness-inc-internal [<delta>] [<display-index>]"
    ##
    local inc="${1:-0.01}" i="${2:-0}"

    local curr
    curr="$(brightness-get-internal "$i")" @TRET

    local n=$((curr+inc))
    if (( n > 1 )) ; then
        n=1
    elif (( n < 0 )) ; then
        n=0
    fi

    brightness-set-internal "$n" "$i"
}
##
function h-ddc-lock-do {
    : "usage: h-ddc-lock-do <m1ddc-display> <command> [<args>...]
Runs the command holding an exclusive lock on that panel's DDC bus.

DDC is one shared resource with no atomicity, and four writers reach it
independently: the hyper+F1/F2 key repeat, [agfi:display-black-on-loop]'s
re-assert, [agfi:brightness-auto-loop], and [agfi:display-black-off]'s restore.
One m1ddc round trip costs 200-380ms here while key repeat is ~30ms, and
[agfi:awaysh-fast] detaches every press, so they overlap by roughly ten to one.

Unserialised they do not merely lose steps. Measured on a PHL 279P1: ten
concurrent \`brightness-dec' left the panel one step *brighter* than it
started, where ten sequential ones moved it eight. \`chg' is a
read-modify-write that m1ddc performs internally -- reliable on its own (see
the note in [agfi:brightness-get-ddc], 40 consecutive round trips landing
exactly) and arbitrary under contention.

\`zsystem flock' rather than redis: the lock must be released when its holder
dies, which a file descriptor does for free and a redis key with a TTL cannot.
Too short a TTL expires mid-write and silently restores the two-writer bug;
too long wedges the brightness keys until it lapses. It is also built into
zsh, so it can never be the missing dependency that flock(1) -- homebrew-only
on darwin -- would be."
    ##
    local i="$1" ; shift
    assert-args i @RET

    local timeout="${ddc_lock_timeout:-10}"
    local lockfile="${TMPDIR:-/tmp}/ddc-lock-${i}"

    zmodload zsh/system @RET
    : >> "$lockfile" 2>/dev/null || true

    local lock_fd
    if ! zsystem flock -t "$timeout" -f lock_fd "$lockfile" 2>/dev/null ; then
        #: A wait this long means something is wedged, and a brightness key that
        #: does nothing at all is worse than one that races. Say so and proceed.
        ecerr "$0: timed out after ${timeout}s waiting for the DDC lock on display ${i}; proceeding unserialised"
        reval "$@"
        return $?
    fi

    {
        reval "$@"
    } always {
        exec {lock_fd}>&-
    }
}

typeset -g ddc_log_file="${ddc_log_file-${HOME}/logs/ddc.log}"
#: Where [agfi:h-ddc-log] appends. Empty disables it.
typeset -g ddc_log_max_kb="${ddc_log_max_kb:-1024}"
#: Past this size the log is cut down to its newer half.

typeset -gA h_ddc_log_last
#: The last line logged per display and attribute, so a long-lived loop that
#: re-asserts the same value every few seconds logs it once rather than
#: thousands of times. Per process: a garden call is a fresh fork and always
#: logs.

function h-ddc-log {
    : "usage: h-ddc-log <key> <message>
Appends one timestamped line, with the calling functions, to \$ddc_log_file.
\`key' names what the line is about (display/attribute); a line identical to
the previous one for the same key is skipped."
    #: Nothing recorded DDC writes before this, so when contrast landed
    #: somewhere surprising there was no way to tell which path wrote it. The
    #: callers are the point: they are what separates a blackout restore from a
    #: key press from a loop iteration.
    ##
    local log="${ddc_log_file}" max_kb="${ddc_log_max_kb:-1024}"
    local key="$1" msg="$2"
    test -n "$log" || return 0

    #: The first few real callers, skipping the plumbing every write passes
    #: through on its way here.
    local fr
    local -a callers=()
    for fr in "${funcstack[@]:1}" ; do
        [[ "$fr" == (h-ddc-*|h-m1ddc*|reval|assert|silent|eval|\(eval\)) ]] && continue
        callers+=("$fr")
        (( $#callers >= 4 )) && break
    done
    local line="${msg} [${(j:<:)callers}]"
    [[ "${h_ddc_log_last[$key]}" == "$line" ]] && return 0
    h_ddc_log_last[$key]="$line"

    zmodload zsh/datetime 2>/dev/null
    zmodload -F zsh/stat b:zstat 2>/dev/null
    #: The trailing slash makes [agfi:bottomdir] take it as the directory.
    ensure-dir "${log:h}/" 2>/dev/null || return 0

    local -a st=()
    if zstat -A st +size -- "$log" 2>/dev/null && (( st[1] > max_kb * 1024 )) ; then
        local tmp="${log}.tmp.$$"
        local -i n
        n="$(command wc -l < "$log")" 2>/dev/null || n=0
        command tail -n $(( n / 2 + 1 )) -- "$log" > "$tmp" 2>/dev/null \
            && command mv -f -- "$tmp" "$log" 2>/dev/null
        command rm -f -- "$tmp" 2>/dev/null
    fi

    print -r -- "$(strftime '%Y-%m-%d %H:%M:%S' "${EPOCHSECONDS}") pid=$$ ${line}" >> "$log" 2>/dev/null
    return 0
}

function h-m1ddc-unlocked {
    : "usage: h-m1ddc-unlocked <m1ddc-display> <m1ddc-args>...
One m1ddc call on that display, logging writes. Only for code that already
holds the display's lock through [agfi:h-ddc-lock-do]; everything else uses
[agfi:h-m1ddc]."
    ##
    local i="$1" ; shift
    assert-args i @RET

    case "$1" in
        set|chg)
            #: m1ddc prints the value it actually wrote, which is the one fact
            #: a corrupt read inside `chg' would change, so it is logged.
            local out ret=0
            out="$(command m1ddc display "$i" "$@")" || ret=$?
            h-ddc-log "${i}/${2}" "display=${i} ${*} -> $(gquote-sq "$out") exit=${ret}"
            [[ -n "$out" ]] && ec "$out"
            return $ret
            ;;
        *)
            command m1ddc display "$i" "$@"
            ;;
    esac
}

function h-m1ddc {
    : "usage: h-m1ddc <m1ddc-display> <m1ddc-args>...
Every per-panel DDC access goes through here, so the lock in
[agfi:h-ddc-lock-do] cannot be bypassed by adding a call site. The display
number is passed on to m1ddc as well as used as the lock key.

Not used by the \`display list' enumeration, which takes no display number."
    ##
    local i="$1" ; shift
    assert-args i @RET

    h-ddc-lock-do "$i" h-m1ddc-unlocked "$i" "$@"
}

function brightness-ddc-max {
    : "usage: brightness-ddc-max [<m1ddc-display>]
The panel's own maximum luminance. Costs a DDC round trip, which is why the
conversion helpers read \$brightness_ddc_max instead."
    # @appleSiliconOnly
    ##
    local i="${1:-1}"

    assert isAppleSilicon @MRET
    ensure-dep-m1ddc @RET

    h-m1ddc "$i" max luminance
}

function brightness-get-ddc {
    : "usage: brightness-get-ddc [<m1ddc-display>]"
    # @appleSiliconOnly
    ##
    local i="${1:-1}"

    assert isAppleSilicon @MRET
    ensure-dep-m1ddc @RET

    local max="${brightness_ddc_max:-100}"
    local raw
    raw="$(h-m1ddc-get "$i" luminance)" @TRET

    #: %f, to match the format nriley `brightness` prints. Bare zsh float
    #: arithmetic would give '0.34999999999999998' here.
    printf '%f\n' $((raw*1.0/max))
}

function h-m1ddc-get {
    : "usage: h-m1ddc-get <m1ddc-display> <luminance|contrast|...>
One validated DDC reading, as a raw integer."
    ##
    h-m1ddc-get-via h-m1ddc "$@"
}

function h-m1ddc-get-via {
    : "usage: h-m1ddc-get-via <h-m1ddc|h-m1ddc-unlocked> <m1ddc-display> <attr>
The body of [agfi:h-m1ddc-get], with the runner named, so a caller already
holding the display's lock can read without taking it a second time."
    ##
    local runner="$1" i="$2" attr="$3"
    assert-args runner i attr @RET

    #: DDC reads come back corrupt now and then — measured here at roughly 1 in
    #: 13 over a USB-C hub, returning '-7' for a panel pinned at 50. m1ddc still
    #: exits 0 on those, so the exit code tells us nothing and the only usable
    #: signal is the value being out of range. Re-read when it is.
    #:
    #: m1ddc's own `chg' does the same read with none of this checking -- see
    #: [agfi:h-ddc-level-inc] -- which is why nothing here uses it any more.
    local max="${brightness_ddc_max:-100}"
    local -i tries="${brightness_ddc_retries:-3}"
    local raw='' n=0
    while (( n < tries )) ; do
        (( n++ ))

        raw="$("$runner" "$i" get "$attr" 2>/dev/null)" || continue

        #: `<->` matches non-negative integers, so a corrupt '-7' fails here.
        if [[ "$raw" == <-> ]] && (( raw <= max )) ; then
            ec "$raw"
            return 0
        fi
        h-ddc-log "${i}/${attr}/bad-read" "display=${i} get ${attr} -> $(gquote-sq "$raw") rejected (try ${n})"
    done

    ecerr "$0: display ${i} gave no valid ${attr} in ${tries} tries (last: $(gquote-sq "$raw"))"
    return 1
}

function contrast-get-ddc {
    : "usage: contrast-get-ddc [<m1ddc-display>]
Contrast as 0..1, on the same scale as the brightness functions."
    # @appleSiliconOnly
    ##
    local i="${1:-1}"

    assert isAppleSilicon @MRET
    ensure-dep-m1ddc @RET

    local max="${brightness_ddc_max:-100}"
    local raw
    raw="$(h-m1ddc-get "$i" contrast)" @TRET

    printf '%f\n' $((raw*1.0/max))
}

function contrast-set-ddc {
    : "usage: contrast-set-ddc <0..1> [<m1ddc-display>]"
    # @appleSiliconOnly
    ##
    local v="$1" i="${2:-1}"
    assert-args v @RET

    assert isAppleSilicon @MRET
    ensure-dep-m1ddc @RET

    local max="${brightness_ddc_max:-100}"
    local n
    n="$(printf '%.0f' $((v*max)))"
    if (( n > max )) ; then
        n=$max
    elif (( n < 0 )) ; then
        n=0
    fi

    silent h-m1ddc "$i" set contrast "$n"
}

function contrast-inc-ddc {
    : "usage: contrast-inc-ddc [<delta>] [<m1ddc-display>]
The contrast twin of [agfi:brightness-inc-ddc]. The hyper+ctrl+F1/F2 key
repeat comes through here."
    # @appleSiliconOnly
    ##
    local inc="${1:-0.01}" i="${2:-1}"

    assert isAppleSilicon @MRET
    ensure-dep-m1ddc @RET

    h-ddc-level-inc "$i" contrast "$inc"
}

function h-ddc-level-inc {
    : "usage: h-ddc-level-inc <m1ddc-display> <luminance|contrast> <delta 0..1>
A validated read-modify-write under one hold of the display's lock."
    #: This replaced m1ddc's own `chg', which looked like the safe choice -- one
    #: process, the read done inside m1ddc -- and is not. m1ddc 1.2.0's `chg'
    #: reads the panel the same way `get' does, takes the current and maximum
    #: values from one 12-byte reply as signed bytes with no checksum, and
    #: writes current+delta clamped to *that reply's* maximum. A corrupt reply,
    #: which [agfi:h-m1ddc-get] measures at about one read in thirteen here, is
    #: therefore written straight back to the panel, and nothing above m1ddc
    #: can see it. The old "40 +1/-1 pairs landed exactly" check was a single
    #: sample, which misses a 1-in-13 fault about 4% of the time.
    #:
    #: The bus cost is the same -- one read, one write -- but the read is
    #: validated and retried, and the write is an absolute `set' of a value
    #: computed here. Both happen inside one hold of the lock, so no other
    #: writer can land between them. The inner calls go through
    #: [agfi:h-m1ddc-unlocked], because taking the flock again from the same
    #: process would deadlock.
    ##
    local i="$1" attr="$2" inc="$3"
    assert-args i attr inc @RET

    local max="${brightness_ddc_max:-100}"
    local n
    n="$(printf '%.0f' $((inc*max)))"

    #: printf rounds a small delta to 0 (or to '-0'); skip the pointless write.
    (( n == 0 )) && return 0

    h-ddc-lock-do "$i" h-ddc-level-inc-unlocked "$i" "$attr" "$n"
}

function h-ddc-level-inc-unlocked {
    : "usage: h-ddc-level-inc-unlocked <m1ddc-display> <attr> <raw-delta>
The body of [agfi:h-ddc-level-inc]; the caller holds the lock."
    ##
    local i="$1" attr="$2" n="$3"
    assert-args i attr n @RET

    local max="${brightness_ddc_max:-100}"
    local cur
    cur="$(h-m1ddc-get-via h-m1ddc-unlocked "$i" "$attr")" @TRET

    local -i target=$(( cur + n ))
    (( target > max )) && target=$max
    (( target < 0 )) && target=0
    (( target == cur )) && return 0

    silent h-m1ddc-unlocked "$i" set "$attr" "$target"
}

function brightness-set-ddc {
    : "usage: brightness-set-ddc <0..1> [<m1ddc-display>]"
    # @appleSiliconOnly
    ##
    local v="$1" i="${2:-1}"
    assert-args v @RET

    assert isAppleSilicon @MRET
    ensure-dep-m1ddc @RET

    local max="${brightness_ddc_max:-100}"
    local n
    n="$(printf '%.0f' $((v*max)))"
    if (( n > max )) ; then
        n=$max
    elif (( n < 0 )) ; then
        n=0
    fi

    silent h-m1ddc "$i" set luminance "$n"
}

function brightness-inc-ddc {
    : "usage: brightness-inc-ddc [<delta>] [<m1ddc-display>]
A validated read-modify-write through [agfi:h-ddc-level-inc], not m1ddc's
own \`chg\`; see there for why. The hyper+F1/F2 key repeat comes through here."
    # @appleSiliconOnly
    ##
    local inc="${1:-0.01}" i="${2:-1}"

    assert isAppleSilicon @MRET
    ensure-dep-m1ddc @RET

    h-ddc-level-inc "$i" luminance "$inc"
}
##
function brightness-get {
    : "usage: brightness-get [<selector>]
Brightness as 0..1, one line per selected display.
Selectors: see [agfi:h-brightness-select]."
    ##
    local sel="${1:-${brightness_display:-main}}"

    h-brightness-dispatch "$sel" get
}

function brightness-set {
    : "usage: brightness-set <0..1> [<selector>]"
    ##
    local v="$1" sel="${2:-${brightness_display:-main}}"
    assert-args v @RET

    h-brightness-dispatch "$sel" set "$v"
}

function brightness-inc {
    : "usage: brightness-inc [<delta>] [<selector>]"
    ##
    local inc="${1:-0.01}" sel="${2:-${brightness_display:-main}}"

    h-brightness-dispatch "$sel" inc "$inc"
}

function brightness-dec {
    : "usage: brightness-dec [<delta>] [<selector>]"
    ##
    local amount="${1:-0.01}" sel="${2:-${brightness_display:-main}}"

    brightness-inc $((amount*-1)) "$sel"
}
##
#: Contrast, on the same 0..1 scale and with the same selectors as brightness.
#: DDC-only: IOKit exposes no contrast, so a built-in panel resolves to a
#: backend that has no contrast leaf and [agfi:h-display-level-dispatch] says
#: so per display rather than failing the whole call.
#:
#: Deliberately no selector-suffixed forms (`contrast-set-all'), for the reason
#: spelled out where the display-black ones are generated: `contrast-set' takes
#: its value first, so the suffix would sit where the value goes.
##
function contrast-get {
    : "usage: contrast-get [<selector>]
Contrast as 0..1, one line per selected display.
Selectors: see [agfi:h-brightness-select]."
    ##
    local sel="${1:-${brightness_display:-main}}"

    h-display-level-dispatch contrast "$sel" get
}

function contrast-set {
    : "usage: contrast-set <0..1> [<selector>]"
    ##
    local v="$1" sel="${2:-${brightness_display:-main}}"
    assert-args v @RET

    h-display-level-dispatch contrast "$sel" set "$v"
}

function contrast-inc {
    : "usage: contrast-inc [<delta>] [<selector>]"
    ##
    local inc="${1:-0.01}" sel="${2:-${brightness_display:-main}}"

    h-display-level-dispatch contrast "$sel" inc "$inc"
}

function contrast-dec {
    : "usage: contrast-dec [<delta>] [<selector>]"
    ##
    local amount="${1:-0.01}" sel="${2:-${brightness_display:-main}}"

    contrast-inc $((amount*-1)) "$sel"
}
##
#: Blanking a display takes a different route per panel, because "brightness 0"
#: does not mean the same thing on both:
#:   built-in  IOKit brightness 0 really does cut the backlight; the panel goes
#:             black and that is all it takes.
#:   external  DDC luminance 0 is only the *dimmest* backlight setting, not off.
#:             It stays visibly lit, so the image is blacked in software with a
#:             zero gamma table and the DDC levels are floored underneath it.
#: Neither one powers the monitor down — see `display-off` for that.
##
display_black_fallback_brightness="${display_black_fallback_brightness:-0.5}"
display_black_fallback_contrast="${display_black_fallback_contrast:-0.75}"
#: Where [agfi:display-black-off] lands a display whose remembered level is
#: unknown and which has no last-good level either. See
#: [agfi:h-display-black-restore-row] for why an unknown level is never "leave
#: it alone", and [agfi:h-display-level-last-good] for what is tried first.

typeset -g display_black_restore_floor_brightness="${display_black_restore_floor_brightness:-0.1}"
typeset -g display_black_restore_floor_contrast="${display_black_restore_floor_contrast:-0.1}"
#: The lowest level a blackout restore puts back, and the lowest fresh reading
#: [agfi:display-black-on] believes. A restore that lands below these looks
#: exactly like a blackout that did not end. And a reading below them, taken
#: just before blanking, is far more often a restore that has not landed yet
#: than a real setting; a real one that low is still on record as the last-good
#: level, and comes back raised to the floor.

typeset -g display_level_last_good_prefix="${display_level_last_good_prefix:-display_level_last_good}"
#: Redis key prefix for the last-good levels: one plain key per display and
#: family, `<prefix>:<UUID>:<brightness|contrast>', holding "<level> <epoch>".
#: Plain keys rather than one shared value, so every write is atomic and
#: hammerspoon/core/blackout-lock.lua can read one with a bare GET.

redis-defvar display_black_saved
#: TSV lines: display-id, backend, backend-local id, brightness, contrast,
#: gamma-applied, display UUID. Doubles as the "is anything blanked" flag for
#: [agfi:display-black-p]. Rows written before the UUID existed have six
#: fields, and still restore: see [agfi:h-display-black-row-key].

redis-defvar display_black_pending
#: The same TSV, for a display that was not attached when its blackout ended:
#: a *pending row*. [agfi:display-black-off] parks one here and restores it the
#: next time that display is around, so unplugging a monitor mid-blackout does
#: not lose the level it was blanked from.
#:
#: A second key rather than a flag in display_black_saved, because that key is
#: the "is anything blanked" test, and hammerspoon/core/blackout-lock.lua reads
#: it raw over redis to decide whether to re-arm the keyboard lock after a
#: reload. A row that cannot be cleared would keep arming that lock in front of
#: a lit screen. Nothing is blanked on a display that is not there, so pending
#: rows must not count.

function h-display-black-row-key {
    : "usage: h-display-black-row-key <display-id> [<uuid>]
Sets REPLY to the key a saved row is matched on: u:<UUID> when the UUID is
known, else c:<display-id>."
    #: @duplicateCode/736a48d066f9273d3104c8dd2c69713b
    #: The CGDirectDisplayID is not guaranteed stable across a hotplug, and
    #: this machine has had parked rows under ids (34, 36) that no attached
    #: display uses. The UUID is the identity both sides report for the same
    #: panel, so a row is matched on it, falling back to the id only for a row
    #: written before rows carried one. A current display is looked up under
    #: both of its keys, UUID first, which is what lets such a legacy row still
    #: find its display.
    ##
    local id="$1" uuid="$2"

    if [[ -n "$uuid" && "$uuid" != '-' ]] ; then
        REPLY="u:${(U)uuid}"
    else
        REPLY="c:${id}"
    fi
}

function h-display-black-row-resolve {
    : "usage: h-display-black-row-resolve <row-display-id> [<row-uuid>]
Sets REPLY to the key under which a saved row's display is attached now, as
built by [agfi:display-black-off] in \$cur_backend and \$cur_uuid; or to the
row's own key when it is not attached."
    #: A row with a UUID resolves by UUID only -- another display may have
    #: inherited its id -- except against a display whose UUID cannot be
    #: read now (no m1ddc), where the id is all there is to go on.
    ##
    h-display-black-row-key "$1" "$2"
    if [[ "$REPLY" == u:* ]] && (( ! ${+cur_backend[$REPLY]} )) && [[ "${cur_uuid[c:$1]}" == '-' ]] ; then
        REPLY="c:$1"
    fi
}

function h-display-black-attached {
    : "TSV: display-id, backend, backend-local id, display UUID, for every
attached display.

A projection of [agfi:brightness-displays]. The saved rows carry a
backend-local id too, but that one is *positional* -- the m1ddc display number,
or the \`brightness -l\` index -- so a display set that changed while the screen
was black renumbers it underneath them. Restoring re-resolves through here
instead of trusting the row, or monitor A's remembered level lands on monitor
B."
    ##
    local line
    local -a f
    for line in "${(@f)$(brightness-displays)}" ; do
        [[ -n "$line" ]] || continue
        f=("${(@ps:\t:)line}")
        #: f: 1 index  2 backend  3 local-id  4 main|-  5 built-in|external  6 name  7 display-id  8 uuid

        printf '%s\t%s\t%s\t%s\n' "$f[7]" "$f[2]" "$f[3]" "${f[8]:--}"
    done
}

function h-display-black-gamma {
    : "usage: h-display-black-gamma <display-id> on|off
Zeroes one screen's gamma table. Matched on the CGDirectDisplayID, which is
exactly what \`hs.screen:id()\` returns."
    ##
    local id="$1" mode="$2"
    assert-args id mode @RET

    if [[ "$mode" == on ]] ; then
        silent hammerspoon -c "for _, s in ipairs(hs.screen.allScreens()) do if s:id() == ${id} then s:setGamma({red=0,green=0,blue=0},{red=0,green=0,blue=0}) end end"
    else
        #: Global, and deliberately so. Per-screen we could only force gamma
        #: back to identity, which would flatten a real calibration or Night
        #: Shift; `restoreGamma` puts back what macOS actually had. Blanking is
        #: the only thing here that touches gamma, so restoring every screen
        #: cannot lose anything.
        silent hammerspoon -c 'hs.screen.restoreGamma()'
    fi
}

function h-display-black-level-usable {
    : "usage: h-display-black-level-usable <level> [<floor>]
Whether a level is worth trusting: a number above zero, and not below <floor>
when one is given.

Zero is not. It is either a display we have already blanked, or -- the case
that actually bit -- a restore that has not landed yet: DDC writes are slow,
and pressing F1 again right after F2 catches exactly that window. Remembering
a zero makes the next [agfi:display-black-off] \"restore\" the screen to black,
and a few rounds of on-off ratchet the level down for good. A reading just
above zero is the same window caught a moment later, which is what the floor
is for."
    ##
    local level="$1" floor="${2:-0}"

    [[ -n "$level" && "$level" != '-' ]] || return 1
    #: A number, with either decimal mark.
    [[ "$level" =~ '^([0-9]+([.,][0-9]*)?|[.,][0-9]+)$' ]] || return 1
    level="${level/,/.}"
    [[ "$level" == .* ]] && level="0${level}"

    (( level > 0 && level >= floor ))
}

function h-display-level-last-good-note {
    : "usage: h-display-level-last-good-note <uuid> <family> <level>
Records a trusted reading as that display's last-good level."
    #: Called by [agfi:h-display-level-dispatch] for every reading it hands
    #: back while nothing is blanked, which covers every hyper+F1/F2 and
    #: hyper+ctrl+F1/F2 press: the stepper reads the level after each step.
    #: That is what a blackout restore falls back to when the pre-blank reading
    #: was lost, instead of a fixed constant.
    ##
    local prefix="${display_level_last_good_prefix:-display_level_last_good}"
    local uuid="$1" family="$2" level="$3"

    [[ -n "$uuid" && "$uuid" != '-' ]] || return 0
    h-display-black-level-usable "$level" || return 0

    zmodload zsh/datetime 2>/dev/null
    silent redism set "${prefix}:${(U)uuid}:${family}" "${level} ${EPOCHSECONDS}" || true
}

function h-display-level-last-good {
    : "usage: h-display-level-last-good <uuid> <family>
Prints that display's last-good level, or fails when there is none."
    ##
    local prefix="${display_level_last_good_prefix:-display_level_last_good}"
    local uuid="$1" family="$2"

    [[ -n "$uuid" && "$uuid" != '-' ]] || return 1

    local v
    v="$(redism get "${prefix}:${(U)uuid}:${family}" 2>/dev/null)" || return 1
    v="${v%% *}"
    h-display-black-level-usable "$v" || return 1

    ec "$v"
}

function h-display-black-restore-level {
    : "usage: h-display-black-restore-level <saved> <uuid> <family> <fallback> <floor>
The level a restore writes: the saved one, else the last-good one, else the
fallback, and never below the floor."
    #: @duplicateCode/736a48d066f9273d3104c8dd2c69713b
    ##
    local level="$1" uuid="$2" family="$3" fallback="$4" floor="$5"

    if ! h-display-black-level-usable "$level" ; then
        level="$(h-display-level-last-good "$uuid" "$family")" || level="$fallback"
    fi
    level="${level/,/.}"
    (( level < floor )) && level="$floor"

    ec "$level"
}

function h-display-black-restore-row {
    : "usage: h-display-black-restore-row <saved-backend> <current-backend> <local-id> <brightness> <contrast> [<uuid>]
Puts one display's levels back. Shared by the saved walk and the pending drain
in [agfi:display-black-off] so the two cannot drift apart.

Two backends, and they answer different questions. The *saved* one is what
could drive the display when it was blanked, so it says what was floored and
therefore what is owed. The *current* one, re-resolved through
[agfi:h-display-black-attached] along with the local id, says how to pay. They
disagree when m1ddc appeared or went away in between, and reading the current
one for both would let a gamma-only row -- which floored nothing -- push a panel
to the fallback level.

An unknown level is not \"leave it alone\". A row exists only because
[agfi:display-black-on] floored that display, so \`-' means \"we floored it and
lost the reading\": leaving it alone leaves a built-in backlight off, or an
external panel at DDC luminance 0 with contrast 0, washed out with nothing on
screen to say why -- and \`brightness-set 1' does not fix that one, because
brightness is not the axis that moved. So it lands on the display's last-good
level, or failing that on \$display_black_fallback_*, and in every case no
lower than \$display_black_restore_floor_*. The \`none' guard is what makes
that safe."
    ##
    local floor_b="${display_black_restore_floor_brightness:-0.1}"
    local floor_c="${display_black_restore_floor_contrast:-0.1}"
    local fallback_b="${display_black_fallback_brightness:-0.5}"
    local fallback_c="${display_black_fallback_contrast:-0.75}"
    local was="$1" now="$2" i="$3" b="$4" c="$5" uuid="${6:--}"
    assert-args was now i @RET
    #: `uuid' is the attached display's, not the row's, so a row written
    #: before rows carried one still finds its last-good level.
    #: @duplicateCode/736a48d066f9273d3104c8dd2c69713b

    #: A gamma-only row floored nothing, so there is nothing to put back. The
    #: unconditional gamma restore in [agfi:display-black-off] has already
    #: un-blacked it.
    [[ "$was" == none ]] && return 0

    #: [agfi:display-black-off] parks such a row before it gets here; this is
    #: the guard for any other caller.
    if [[ "$now" == none ]] ; then
        ecerr "$0: display can no longer be driven (was ${was}, now none); levels ${b} / ${c} left unset. For an external panel on Apple Silicon, run: ensure-dep-m1ddc"
        return 1
    fi

    local ret=0 level

    #: A remembered pre-blank level that was written back is also the
    #: display's last-good level from here on. That is what saves a blackout
    #: started straight after this one: its own reading catches the panel
    #: before this write lands, and is refused, and this is what it falls back
    #: to. A fallback or a floor is a guess, and is not remembered.
    level="$(h-display-black-restore-level "$b" "$uuid" brightness "$fallback_b" "$floor_b")"
    if brightness-set-$now "$level" "$i" ; then
        [[ "$level" == "${b/,/.}" ]] && h-display-level-last-good-note "$uuid" brightness "$level"
    else
        ret=$?
    fi

    #: Contrast is DDC-only, and [agfi:display-black-on] only floors it there.
    if [[ "$was" == ddc && "$now" == ddc ]] ; then
        level="$(h-display-black-restore-level "$c" "$uuid" contrast "$fallback_c" "$floor_c")"
        if contrast-set-ddc "$level" "$i" ; then
            [[ "$level" == "${c/,/.}" ]] && h-display-level-last-good-note "$uuid" contrast "$level"
        else
            ret=$?
        fi
    fi

    return $ret
}

function display-black-on {
    : "usage: display-black-on [<selector>]
Blanks the selected display(s), remembering their levels so
[agfi:display-black-off] can put them back. Idempotent: run on an
already-blanked display it re-asserts the blackout and keeps the levels it
remembered the first time, which is what makes [agfi:display-black-on-loop]
possible. Selectors: see [agfi:h-brightness-select]."
    ##
    local floor_b="${display_black_restore_floor_brightness:-0.1}"
    local floor_c="${display_black_restore_floor_contrast:-0.1}"
    local sel="${1:-${brightness_display:-main}}"

    local lines
    lines="$(h-brightness-select "$sel")" @TRET

    #: What we already remember, by row key (see [agfi:h-display-black-row-key]).
    #: A remembered level always wins over a fresh reading, because it is by
    #: definition a pre-blank one: a blanked display reads back as 0, and
    #: remembering *that* would make [agfi:display-black-off] "restore" the
    #: screen to black. Skipping the getter also keeps a slow, flaky DDC read
    #: out of every loop iteration.
    local prev line key
    prev="$(display_black_saved_get)" || prev=''
    local -A prev_b prev_c prev_be
    local -a pf
    for line in "${(@f)prev}" ; do
        [[ -n "$line" ]] || continue
        pf=("${(@ps:\t:)line}")
        #: pf: 1 display-id  2 backend  3 local-id  4 brightness  5 contrast  6 gamma  7 uuid (absent in older rows)
        h-display-black-row-key "$pf[1]" "$pf[7]"
        prev_b[$REPLY]="$pf[4]" prev_c[$REPLY]="$pf[5]" prev_be[$REPLY]="$pf[2]"
    done

    #: A parked row is a pre-blank level too, and the better one: the display it
    #: belongs to has been unplugged and brought back, so it is still floored
    #: and a fresh reading would be the zero this whole dance exists to refuse.
    #: A saved row wins where both exist, being the more recent blanking. A
    #: gamma-only (`none') row floored nothing, so it vouches for nothing: it
    #: must not make a display that later turns up under its id "known" with
    #: no levels.
    local pending
    pending="$(display_black_pending_get)" || pending=''
    for line in "${(@f)pending}" ; do
        [[ -n "$line" ]] || continue
        pf=("${(@ps:\t:)line}")
        [[ "$pf[2]" == none ]] && continue
        h-display-black-row-key "$pf[1]" "$pf[7]"
        (( ${+prev_b[$REPLY]} )) && continue
        prev_b[$REPLY]="$pf[4]" prev_c[$REPLY]="$pf[5]" prev_be[$REPLY]="$pf[2]"
    done

    #: Read everything first, then floor. Floored first, the contrast read
    #: landed straight after the luminance write, inside m1ddc's wait for the
    #: panel, where it fails or reads 0 -- and that lost reading is what
    #: restored contrast to the fixed fallback.
    local b c be g known
    local -a f saved=() seen=() todo=()
    for line in "${(@f)lines}" ; do
        [[ -n "$line" ]] || continue
        f=("${(@ps:\t:)line}")
        #: f: 1 index  2 backend  3 local-id  4 main|-  5 built-in|external  6 name  7 display-id  8 uuid

        b='-' c='-' be="$f[2]" g=n known=''
        for key in "u:${(U)f[8]}" "c:$f[7]" ; do
            (( ${+prev_b[$key]} )) && { known=y ; break }
        done

        if test -n "$known" ; then
            b="$prev_b[$key]" c="$prev_c[$key]"
            #: A display that cannot be driven this time round -- m1ddc's
            #: listing failed once -- keeps the backend it was blanked under.
            #: Recording `none' would tell the restore that nothing was floored,
            #: and it would skip a panel still at luminance 0, contrast 0.
            [[ "$be" == none ]] && be="$prev_be[$key]"
        else
            if [[ "$f[2]" != none ]] ; then
                b="$(brightness-get-$f[2] "$f[3]" 2>/dev/null)" || b='-'
                if ! h-display-black-level-usable "$b" "$floor_b" ; then
                    b="$(h-display-level-last-good "$f[8]" brightness)" || b='-'
                fi
            fi
            if [[ "$f[2]" == ddc ]] ; then
                c="$(contrast-get-ddc "$f[3]" 2>/dev/null)" || c='-'
                if ! h-display-black-level-usable "$c" "$floor_c" ; then
                    c="$(h-display-level-last-good "$f[8]" contrast)" || c='-'
                fi
            fi
            h-ddc-log "${f[7]}/black-on" "display-black-on: id=${f[7]} uuid=${f[8]} backend=${f[2]} remembered brightness=${b} contrast=${c}"
        fi

        #: Only external panels need the software blackout; a built-in one is
        #: already dark from the backlight being off, and leaving its gamma
        #: alone keeps the working display's colour untouched.
        [[ "$f[5]" == external ]] && g=y

        saved+=("$f[7]"$'\t'"$be"$'\t'"$f[3]"$'\t'"$b"$'\t'"$c"$'\t'"$g"$'\t'"${f[8]:--}")
        seen+=("u:${(U)f[8]}" "c:$f[7]")
        todo+=("$line")
    done

    #: Displays this selector did not touch keep their rows; otherwise blanking
    #: the internal panel after the external one would forget how to restore
    #: the external one.
    for line in "${(@f)prev}" ; do
        [[ -n "$line" ]] || continue
        pf=("${(@ps:\t:)line}")
        #: Matched on the row's own key only: a row with a UUID must not be
        #: taken for whichever display has since inherited its id.
        h-display-black-row-key "$pf[1]" "$pf[7]"
        (( $seen[(Ie)$REPLY] )) || saved+=("$line")
    done

    #: Remembered before anything is floored, so a run killed halfway leaves
    #: at worst a row for a display that is not floored yet -- whose restore
    #: writes back the level it already has -- and never a floored display
    #: with no row.
    (( $#saved )) && display_black_saved_set "${(pj:\n:)saved}"

    #: Anything blanked just now is tracked in display_black_saved again, so its
    #: debt is settled; the rest stays parked, except gamma-only rows, which
    #: are owed nothing.
    if [[ -n "$pending" ]] ; then
        local -a park=()
        for line in "${(@f)pending}" ; do
            [[ -n "$line" ]] || continue
            pf=("${(@ps:\t:)line}")
            [[ "$pf[2]" == none ]] && continue
            h-display-black-row-key "$pf[1]" "$pf[7]"
            (( $seen[(Ie)$REPLY] )) || park+=("$line")
        done

        if (( $#park )) ; then
            display_black_pending_set "${(pj:\n:)park}"
        else
            display_black_pending_del
        fi
    fi

    #: What this pass is about to blank, for [agfi:h-display-black-loop] to hold
    #: dark without another listing: <display-id> TAB built-in|external.
    typeset -ga h_display_black_touched
    h_display_black_touched=()

    local ret=0
    for line in "${todo[@]}" ; do
        f=("${(@ps:\t:)line}")
        h_display_black_touched+=("$f[7]"$'\t'"$f[5]")

        if [[ "$f[2]" != none ]] ; then
            brightness-set-$f[2] 0 "$f[3]" || ret=$?
        fi
        if [[ "$f[2]" == ddc ]] ; then
            contrast-set-ddc 0 "$f[3]" || ret=$?
        fi
        if [[ "$f[5]" == external ]] ; then
            h-display-black-gamma "$f[7]" on || ret=$?
        fi
    done

    return $ret
}

function display-black-off {
    : "usage: display-black-off [<selector>]
Undoes [agfi:display-black-on], restoring gamma and the remembered levels. With
no selector it puts back everything that was blanked; with one, only the
displays it matches. Selectors: see [agfi:h-brightness-select]."
    ##
    #: @duplicateCode/736a48d066f9273d3104c8dd2c69713b: blackoutNativeRelease in
    #: hammerspoon/core/blackout-lock.lua does the same in Lua when the garden
    #: call that should reach this fails: the row format, the fallback levels,
    #: the floors, the last-good keys, and the re-resolving by display UUID
    #: then id. Change both together.
    local sel="$1"

    #: Unconditional, and before anything else, so running this bare is always
    #: the way out of a screen left black.
    h-display-black-gamma 0 off

    #: The keyboard lock that hyper+shift+F1 puts up with the blackout
    #: (hammerspoon/core/blackout-lock.lua) comes down here, and unconditionally
    #: for the same reason: this is the one point every unblack path reaches --
    #: F2, [agfi:h-hook-wake], [agfi:h-hook-unlock], or this run bare from
    #: another machine -- so the lock can never outlive the black. Guarded,
    #: because the function is missing on a Hammerspoon whose config failed to
    #: load, and `hs -c` of a nil call would only print an error.
    #:
    #: Two calls, because they are two different events. `blackoutLockOff'
    #: gives the keyboard back; `blackoutEnded' forgets the blackout and is the
    #: only thing that may clear the lock-first mark, which is why merely
    #: unlocking the keyboard no longer cancels it. This function *is* the
    #: black ending, so both belong here. One `hs -c', so a slow garden costs
    #: one round trip rather than two.
    silent hammerspoon -c 'if blackoutLockOff then blackoutLockOff() end; if blackoutEnded then blackoutEnded() end'

    local saved
    local pending
    saved="$(display_black_saved_get)" || saved=''
    pending="$(display_black_pending_get)" || pending=''
    if [[ -z "$saved" && -z "$pending" ]] ; then
        return 0
    fi

    #: Which displays are here *now*, and under which backend-local id, keyed
    #: both ways (see [agfi:h-display-black-row-key]). The saved rows' own ids
    #: are positional and may have been renumbered by a hotplug while the
    #: screen was black; see [agfi:h-display-black-attached].
    local aline key
    local -a af
    local -A cur_backend cur_local cur_id cur_uuid
    for aline in "${(@f)$(h-display-black-attached)}" ; do
        [[ -n "$aline" ]] || continue
        af=("${(@ps:\t:)aline}")
        #: af: 1 display-id  2 backend  3 local-id  4 uuid
        for key in "c:$af[1]" "u:${(U)af[4]}" ; do
            [[ "$key" == 'u:-' ]] && continue
            cur_backend[$key]="$af[2]" cur_local[$key]="$af[3]" cur_id[$key]="$af[1]" cur_uuid[$key]="$af[4]"
        done
    done

    #: No selector means everything. Otherwise collect the keys it resolves
    #: to, and put back only those.
    local -a wanted=()
    if [[ -n "$sel" ]] ; then
        local sline
        local -a sf
        for sline in "${(@f)$(h-brightness-select "$sel")}" ; do
            [[ -n "$sline" ]] || continue
            sf=("${(@ps:\t:)sline}")
            wanted+=("c:$sf[7]" "u:${(U)sf[8]}")
        done
    fi

    local line k ret=0
    local -a f keep=() park=()

    #: Pending rows first: a display that has come back since its blackout
    #: ended is restored here and forgotten. Ones still absent stay pending.
    #: Deliberately not filtered by the selector -- a pending row is an unpaid
    #: debt rather than part of the blackout being ended, and `display-black-off
    #: internal' should still settle the monitor's if the monitor is back.
    #: Gamma-only rows are owed nothing and are dropped.
    for line in "${(@f)pending}" ; do
        [[ -n "$line" ]] || continue
        f=("${(@ps:\t:)line}")
        [[ "$f[2]" == none ]] && continue

        h-display-black-row-resolve "$f[1]" "$f[7]"
        k="$REPLY"
        if (( ! ${+cur_backend[$k]} )) || [[ "$cur_backend[$k]" == none ]] ; then
            park+=("$line")
            continue
        fi

        h-display-black-restore-row "$f[2]" "$cur_backend[$k]" "$cur_local[$k]" "$f[4]" "$f[5]" "${cur_uuid[$k]:-${f[7]:--}}" || ret=$?
    done

    for line in "${(@f)saved}" ; do
        [[ -n "$line" ]] || continue
        f=("${(@ps:\t:)line}")
        #: f: 1 display-id  2 backend  3 local-id  4 brightness  5 contrast  6 gamma-applied  7 uuid

        h-display-black-row-resolve "$f[1]" "$f[7]"
        k="$REPLY"

        if (( $#wanted )) && (( ! $wanted[(Ie)$k] )) ; then
            #: Not selected, so it stays blanked — but the gamma restore above
            #: was global, so put its blackout back.
            keep+=("$line")
            [[ "$f[6]" == y ]] && h-display-black-gamma "${cur_id[$k]:-$f[1]}" on
            continue
        fi

        if (( ! ${+cur_backend[$k]} )) ; then
            #: Unplugged while black. There is nothing to write to, and the
            #: level lives in the monitor's own firmware, so it will still be
            #: floored when it comes back. Park it rather than drop it, and say
            #: so: a DDC panel left at luminance 0 with contrast 0 is a screen
            #: nobody would guess the cause of.
            ecerr "$0: display $f[1] is not attached; parking its levels (brightness $f[4], contrast $f[5]) until it is back"
            park+=("$line")
            continue
        fi

        if [[ "$f[2]" != none && "$cur_backend[$k]" == none ]] ; then
            #: Attached but not drivable right now -- m1ddc's listing failing
            #: once is enough. Dropping the row here used to leave the panel
            #: floored with no record, and the next blackout then read that
            #: floor as the level to come back to. Park it like an absent one.
            ecerr "$0: display $f[1] cannot be driven right now (was $f[2], now none); parking its levels (brightness $f[4], contrast $f[5])"
            park+=("$line")
            continue
        fi

        h-display-black-restore-row "$f[2]" "$cur_backend[$k]" "$cur_local[$k]" "$f[4]" "$f[5]" "${cur_uuid[$k]:-${f[7]:--}}" || ret=$?
    done

    if (( $#keep )) ; then
        display_black_saved_set "${(pj:\n:)keep}"
    else
        display_black_saved_del
    fi

    if (( $#park )) ; then
        display_black_pending_set "${(pj:\n:)park}"
    else
        display_black_pending_del
    fi

    return $ret
}

function display-black-p {
    : "Whether anything is currently blanked."
    ##
    test -n "$(display_black_saved_get)"
}

function display-black-toggle {
    : "usage: display-black-toggle [<selector>]"
    ##
    local sel="${1:-${brightness_display:-main}}"

    if display-black-p ; then
        display-black-off "$sel"
    else
        display-black-on "$sel"
    fi
}
##
#: A one-shot blackout does not stay. macOS restores gamma and brightness on
#: wake, on a display reconfiguration, and whenever a DDC write is lost, so the
#: screen quietly comes back. The `-loop' family re-asserts it every `lo_s'
#: seconds until told to stop.
#:
#: The loop is a marked background subshell, so stopping it is
#: [agfi:kill-marker] and nothing else needs to know it exists.
#: @seeAlso the mark-me pattern in `PE/Zsh.org'.
##
typeset -g DISPLAY_BLACK_LOOP_MARKER='DBLACK_LOOP_MARKER'
#: @duplicateCode/3c6fa3878710efd02f27031fe1dba5a6: the marker is written out
#: again in hammerspoon/core/blackout-lock.lua (kBlackLoopMarker), which kills
#: the loop itself when the garden is down; see [agfi:display-black-off-loop].
#: Short on purpose: [agfi:mark-me] rewrites argv in place, and outside brish
#: there is only as much room as the shell reserved. @seeAlso the note in
#: [agfi:fairgrad-paper-build].

display_black_full_s="${display_black_full_s:-60}"
#: How often the keep-blank loop repeats a full [agfi:display-black-on] when
#: nothing seems to have changed. See [agfi:h-display-black-loop].

function h-display-black-hold {
    : "usage: h-display-black-hold <signature> <built-in-ids> <external-ids>
Prints the signature of the attached displays (the primary one, then every id
and UUID). When it equals the one given, also puts the listed displays (comma
separated CGDirectDisplayIDs) back to black: backlight 0 for the built-in ones,
a zero gamma table for the external ones. When it differs, nothing is touched,
since the ids may belong to other displays by now.

All of it happens inside the running Hammerspoon, so it starts no program that
talks to the window server; see [agfi:h-display-black-loop] for why."
    ##
    local sig="$1" dark="$2" gamma="$3"

    #: No assert: a Hammerspoon that is hung or reloading is expected here, and
    #: the caller has a fallback.
    hammerspoon_assert_p=n h-hammerspoon-eval "
        local dark, gamma = {}, {}
        for _, i in ipairs({${dark}}) do dark[i] = true end
        for _, i in ipairs({${gamma}}) do gamma[i] = true end
        local screens, ids = hs.screen.allScreens(), {}
        for _, s in ipairs(screens) do ids[#ids + 1] = s:id() .. ':' .. (s:getUUID() or '-') end
        table.sort(ids)
        local p = hs.screen.primaryScreen()
        local sig = (p and p:id() or '-') .. ' ' .. table.concat(ids, ' ')
        if sig == '${sig}' then
            local zero = {red = 0, green = 0, blue = 0}
            for _, s in ipairs(screens) do
                if dark[s:id()] and (s:getBrightness() or 0) > 0 then s:setBrightness(0) end
                if gamma[s:id()] then s:setGamma(zero, zero) end
            end
        end
        return sig"
}

function h-display-black-loop {
    : "usage: h-display-black-loop <interval> <selector>
The body of [agfi:display-black-on-loop]. A function rather than an inline
command, both because the marked subshell does not survive a bare builtin (see
[agfi:awaysh-named]) and because the interval has to travel as an argument:
[agfi:awaysh-bnamed] crosses into the brish garden, where our environment does
not follow it, and a quoted \`lo_s=5' word would be read as a command name
rather than an assignment."
    ##
    local dur="$1" sel="$2"
    assert-args dur sel @RET
    #: Detached and once per blackout, so a fresh Mac installs the display
    #: listing tool here without stalling a key or the re-assert loop.
    ensure-dep-brightness @RET

    #: Not simply `loop display-black-on'. Every start of a program that asks
    #: macOS about displays (`brightness', `m1ddc', even a bare
    #: CGGetOnlineDisplayList) leaves one mach port behind in WindowServer, for
    #: good (macOS 27.3.1). At three starts every 5s that reached the kernel's
    #: limit of about 300k ports within days, and macOS killed WindowServer,
    #: which logs the user out. So the frequent check goes through the running
    #: Hammerspoon, and the full pass runs only when:
    #:   - it is the first one;
    #:   - the remembered levels changed under us, e.g. a bare
    #:     [agfi:display-black-off];
    #:   - the attached displays changed;
    #:   - display_black_full_s has passed, and the quick check cannot vouch for
    #:     the result: an external panel is blanked (a lost or undone DDC write
    #:     does not show), the last pass failed, or Hammerspoon did not answer.
    zmodload zsh/datetime @RET

    local sig last='' saved='' due full_ok='' touched
    local -F full_at=0
    local -a dark=() gamma=()
    while true ; do
        due=''
        #: Compared before anything is darkened: a full pass that finds no
        #: remembered level reads the current one, and must not read our zero.
        if (( full_at )) && [[ "$(display_black_saved_get)" == "$saved" ]] ; then
            sig="$(h-display-black-hold "$last" "${(j:,:)dark}" "${(j:,:)gamma}")" || sig=''
        else
            due=y
            sig="$(h-display-black-hold '' '' '')" || sig=''
        fi

        if [[ -n "$sig" && "$sig" != "$last" ]] ; then
            due=y
        elif (( EPOCHREALTIME - full_at >= display_black_full_s )) ; then
            [[ -z "$sig" || -z "$full_ok" ]] && due=y
            (( $#gamma )) && due=y
        fi

        if [[ -n "$due" ]] ; then
            typeset -ga h_display_black_touched
            h_display_black_touched=()
            if display-black-on "$sel" ; then full_ok=y ; else full_ok='' ; fi

            dark=() gamma=()
            for touched in "${h_display_black_touched[@]}" ; do
                case "$touched" in
                    *$'\t'built-in) dark+=("${touched%%$'\t'*}") ;;
                    *) gamma+=("${touched%%$'\t'*}") ;;
                esac
            done
            saved="$(display_black_saved_get)" || saved=''
            [[ -n "$sig" ]] && last="$sig"
            full_at=$EPOCHREALTIME
        fi

        sleep "$dur"
    done
}

function display-black-loop-p {
    : "Whether the keep-blank loop is running."
    ##
    silent pgrep -f "$DISPLAY_BLACK_LOOP_MARKER"
}

function display-black-on-loop {
    : "usage: [lo_s=<seconds>] display-black-on-loop [<selector>]
Blanks the selected display(s) and keeps them blanked, re-asserting every lo_s
seconds (default 5). Stop it with [agfi:display-black-off-loop]. Selectors: see
[agfi:h-brightness-select]."
    ##
    local sel="${1:-${brightness_display:-main}}"
    local dur="${lo_s:-5}"

    #: One instance. Restarting is how you change the interval or the selector.
    kill-marker "$DISPLAY_BLACK_LOOP_MARKER" || true

    #: The brish variant, so the loop outlives the terminal that started it.
    #: The first pass runs immediately, so the screen goes black now rather
    #: than in `dur' seconds.
    awaysh-bnamed "$DISPLAY_BLACK_LOOP_MARKER" h-display-black-loop "$dur" "$sel"
}

function display-black-off-loop {
    : "usage: display-black-off-loop [<selector>]
Stops the keep-blank loop and restores the display(s). The selector only
narrows the restore; the loop is global, so it always stops."
    ##
    #: @duplicateCode/3c6fa3878710efd02f27031fe1dba5a6
    kill-marker "$DISPLAY_BLACK_LOOP_MARKER" || true

    #: [agfi:kill-marker] goes through [agfi:kill-withchildren], so the loop's
    #: own children die with it -- but a grandchild spawned while it was
    #: enumerating can outlive the kill, and an iteration killed midway may
    #: still be holding a slow DDC write. Either one lands *after* the restore
    #: below: re-blanking the screen, or rewriting the remembered levels with a
    #: blanked reading. So wait for the marker to be gone rather than trusting
    #: the kill; a kill that worked breaks out on the first check.
    local i
    for i in {1..20} ; do
        display-black-loop-p || break
        sleep 0.05
    done

    display-black-off "$1"
}

function display-black-toggle-loop {
    : "usage: [lo_s=<seconds>] display-black-toggle-loop [<selector>]"
    ##
    local sel="${1:-${brightness_display:-main}}"

    #: [agfi:display-black-p] as well, so this also gets you out of a blackout
    #: left behind by the non-loop functions.
    if display-black-loop-p || display-black-p ; then
        display-black-off-loop "$sel"
    else
        display-black-on-loop "$sel"
    fi
}
##
#: Selector-suffixed conveniences: display-black-on-all, display-black-toggle-external, ...
#:
#: Only for this family. The brightness getters must NOT get the same treatment:
#: `brightness-get-internal` and `brightness-get-ddc` already exist as backend
#: helpers taking a display index, and `brightness-set-all 0.5` would put the
#: selector where the value goes.
#:
#: h_aliasfn rather than the `aliasfn` alias, since aliases are resolved at parse
#: time and this is built in a loop.
for h_db_fn in display-black-on display-black-off display-black-toggle ; do
    for h_db_sel in main all internal external ; do
        h_aliasfn "${h_db_fn}-${h_db_sel}" "${h_db_fn}" "${h_db_sel}"

        #: The `-loop' versions read as "the -loop version of
        #: display-black-on-all", so the suffix goes last: display-black-on-all-loop.
        h_aliasfn "${h_db_fn}-${h_db_sel}-loop" "${h_db_fn}-loop" "${h_db_sel}"
    done
done
unset h_db_fn h_db_sel
##
function brightness-screen {
	local mode="${1:-1}"

	local screen="$(gmktemp --suffix .png)"
	@opts silent y s 0 @ screenshot-all "$screen"
	local screen_brightness="$(detect_brightness_mode=$mode detect_brightness.py $screen)"
	command rm $screen
	ec $screen_brightness
}

function brightness-auto {
	local darkest="${1:-0.5}"

	local screen_brightness="$(brightness-screen)"
	dvar screen_brightness

	local to=$(( (1 - screen_brightness)*(1 - darkest) + darkest ))
	if (( to > 1 )) ; then
		to=1
	fi
	dvar to
	brightness-set "${to}"
}

function brightness-auto-loop {
	#: brightness-auto takes ~0.5s
	serr @opts s "${lo_s:-3}" @ loop brightness-auto "${@:-0.3}"
}
@opts-setprefix brightness-auto-loop lo
##
function open_command {
  # forked from OMZ
  local open_cmd

  # define the open command
  case "$OSTYPE" in
    darwin*)  open_cmd='open' ;;
    cygwin*)  open_cmd='cygstart' ;;
    linux*)   open_cmd='xdg-open' ;;
    msys*)    open_cmd='start ""' ;;
    *)        echo "Platform $OSTYPE not supported"
              return 1
              ;;
  esac

  # don't use nohup on OSX
  if [[ "$OSTYPE" == darwin* ]]; then
    $open_cmd "$@" &>/dev/null
  else
    awaysh $open_cmd "$@"
  fi
}
##
function location-get-darwin {
	ensure isDarwin @MRET

	##
  # CoreLocationCLI -json | jq .
  ##
  #: [agfi:h-hammerspoon-eval] and not a bare `hammerspoon -c', which sometimes
  #: interleaves '-- Loading extension: inspect' into the JSON.
  h-hammerspoon-eval 'printLocation()' | jq .
  ##
}

function location-get {
  if isDarwin ; then
	  location-get-darwin | jqm '.latitude, .longitude'
  else
    @NA
  fi
}
##
