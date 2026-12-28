#!/bin/zsh -f
# Run scratch-clean.zsh on a directory every Sunday. See docs/scratch-clean.md.
#
#   ./install-scratch-clean.zsh ROOT         # install / re-install
#   ./install-scratch-clean.zsh --uninstall
#
# Run as your normal user. A run missed while the Mac slept happens on wake.
#
# macOS refuses a launchd job access to an external drive. BrishGarden has it
# (see docs/macos-workstation.md), so the job runs the script there.

emulate -L zsh
setopt pipe_fail

label='com.user.scratch-clean'
script="${0:A:h}/scratch-clean.zsh"
garden="${0:A:h:h:h}/zshlang/wrappers/brishz/brishzq.zsh"
log="${HOME}/Library/Logs/scratch-clean.log"
plist="${HOME}/Library/LaunchAgents/${label}.plist"
domain="gui/$(id -u)"

die() { print -ru2 -- "$*" ; exit 1 }
(( EUID == 0 )) && die 'Run this as your normal user.'

if [[ "${1:-}" == --uninstall ]] ; then
    launchctl bootout "${domain}/${label}" 2>/dev/null
    command rm -f -- "$plist"
    exit 0
fi
root="${${1:?usage: install-scratch-clean.zsh ROOT | --uninstall}:A}"
[[ -d "$root" ]] || die "not there: ${root}"
[[ -x "$garden" ]] || die "not there: ${garden}"

command mkdir -p -- "${plist:h}" "${log:h}"
command plutil -create xml1 "$plist" || die 'cannot write the plist'
put() { command plutil -insert "$@" "$plist" || die "plutil: $*" }
put Label -string "$label"
put ProgramArguments -array
i=0
for arg in "$garden" "$script" "$root" --apply ; do
    put "ProgramArguments.${i}" -string "$arg"
    (( i++ ))
done
put EnvironmentVariables -dictionary
put EnvironmentVariables.PATH -string "/opt/homebrew/bin:/usr/local/bin:/usr/bin:/bin:/usr/sbin:/sbin"
put StartCalendarInterval -dictionary
put StartCalendarInterval.Weekday -integer 0
put StartCalendarInterval.Hour -integer 4
put StartCalendarInterval.Minute -integer 40
put ProcessType -string Background
put LowPriorityIO -bool true
put StandardOutPath -string "$log"
put StandardErrorPath -string "$log"

launchctl bootout "${domain}/${label}" 2>/dev/null
launchctl bootstrap "$domain" "$plist" || die 'launchctl refused the job'
print -r -- "Installed: Sundays at 04:40, log in ${log}"
