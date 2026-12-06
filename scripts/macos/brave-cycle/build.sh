#!/bin/sh
set -eu
src=$(CDPATH='' cd -- "$(dirname -- "$0")" && pwd)
app=${1:-"${HOME}/Applications/Brave Cycle.app"}
case "$app" in *.app) ;; *) echo 'Expected a destination ending in .app' >&2; exit 2 ;; esac
if [ -e "$app" ]; then
    echo "Already exists: $app. Build to a fresh path and replace the old copy after quitting it." >&2
    exit 1
fi
parent=$(dirname -- "$app")
mkdir -p "$parent"
stage=$(mktemp -d "$parent/.brave-cycle.XXXXXXXX")
trap 'rm -rf -- "$stage"' EXIT
contents="$stage/Brave Cycle.app/Contents"
mkdir -p "$contents/MacOS"
cp "$src/Info.plist" "$contents/Info.plist"
xcrun swiftc -O -target "$(uname -m)-apple-macos12.0" "$src/Cycle.swift" "$src/Brave.swift" "$src/Keys.swift" "$src/main.swift" -o "$contents/MacOS/BraveCycle"
codesign --force --sign "${BRAVE_CYCLE_SIGN_IDENTITY:--}" "$stage/Brave Cycle.app"
codesign --verify --strict "$stage/Brave Cycle.app"
mv -n "$stage/Brave Cycle.app" "$app"
test ! -d "$stage/Brave Cycle.app"
echo "$app"
