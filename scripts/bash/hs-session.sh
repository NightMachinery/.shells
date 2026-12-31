#!/bin/bash
# hs, usable from a shell that is outside the desktop login session.
#
# After WindowServer dies and the user logs in again, programs that survived
# (tmux, the Brish garden, the Paseo daemon) stay in the old session. There `hs`
# finds no Hammerspoon and hangs. This runs the same command as a one-shot
# launchd job in the current desktop session. In a normal shell it just runs hs.
#
# Install: ln -sf ~/scripts/bash/hs-session.sh ~/bin/hs
# HS_REAL overrides the real binary. Stdin is passed on only with `-s`.
real=${HS_REAL:-/Applications/DroppedSpoon.app/Contents/Frameworks/hs/hs}
[ "$(/bin/launchctl managername 2>/dev/null)" = Aqua ] && exec "$real" "$@"

uid=$(/usr/bin/id -u)
d=$(/usr/bin/mktemp -d "${TMPDIR:-/tmp}/hs-session.XXXXXX") || exit 1
label=org.night.hs-session.${d##*.}.$$
cleanup() { /bin/launchctl bootout "gui/$uid/$label" 2>/dev/null; /bin/rm -rf "$d"; }
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM HUP

in=/dev/null
for a in "$@"; do
  case $a in -s) in=$d/in; /bin/cat > "$in"; break ;; esac
done

/usr/bin/mkfifo "$d/done" || exit 1
{
  printf 'cd %q 2>/dev/null\n' "$PWD"
  printf '%q ' "$real" "$@"
  printf '< %q > %q 2> %q\n' "$in" "$d/out" "$d/err"
  printf 'echo $? > %q\n' "$d/done"
} > "$d/job"
/bin/cat > "$d/job.plist" <<P
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict>
<key>Label</key><string>$label</string>
<key>ProgramArguments</key><array><string>/bin/bash</string><string>$d/job</string></array>
<key>RunAtLoad</key><true/><key>ProcessType</key><string>Interactive</string>
</dict></plist>
P
/bin/launchctl bootstrap "gui/$uid" "$d/job.plist" || { echo "hs: no desktop session to run in" >&2; exit 69; }
read -r rc < "$d/done"
/bin/cat "$d/out"
/bin/cat "$d/err" >&2
exit "${rc:-1}"
