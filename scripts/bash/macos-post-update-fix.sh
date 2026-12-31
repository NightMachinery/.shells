#!/bin/bash
# Redoes the system settings that a macOS upgrade undoes.
#
#   macos-post-update-fix.sh --check             show what is missing (no root)
#   sudo -kA /bin/bash macos-post-update-fix.sh  repair it
#
# 1. Hides the blue Caps Lock / input-language bubble at the text cursor. The
#    upgrade to 27.3.1 deleted /Library/Preferences/FeatureFlags on one Mac.
#    Needs a restart to take effect.
# 2. Moves Apple's /etc/zshrc and /etc/zprofile aside to .bak, because every
#    upgrade puts them back. New shells pick it up.
set -u
flag=/Library/Preferences/FeatureFlags/Domain/UIKit.plist
key=redesigned_text_cursor
pb=/usr/libexec/PlistBuddy

flag_ok() { [ "$("$pb" -c "Print :$key:Enabled" "$flag" 2>/dev/null)" = false ]; }

check() {
  local bad=0 f
  if flag_ok; then echo "ok       cursor bubble hidden"; else echo "MISSING  $flag"; bad=1; fi
  for f in /etc/zshrc /etc/zprofile; do
    if [ -e "$f" ]; then echo "PRESENT  $f (Apple's copy is back)"; bad=1; else echo "ok       $f moved aside"; fi
  done
  return "$bad"
}

case "${1-}" in
  --check) check; exit ;;
  '') ;;
  *) echo "usage: $0 [--check]" >&2; exit 2 ;;
esac
[ "$(id -u)" = 0 ] || { echo "run it with: sudo -kA /bin/bash $0" >&2; exit 1; }

if ! flag_ok; then
  /bin/mkdir -p "${flag%/*}" || exit 1
  "$pb" -c "Set :$key:Enabled false" "$flag" >/dev/null 2>&1 ||
    "$pb" -c "Add :$key:Enabled bool false" "$flag" >/dev/null || exit 1
  /bin/chmod 644 "$flag"
fi
for f in /etc/zshrc /etc/zprofile; do
  if [ -e "$f" ]; then /bin/mv -f "$f" "$f.bak" || exit 1; fi
done
check
