# Showing an APK to Google before a phone installs it

Android asks to "scan app" each time you open an APK that Google has never
seen, so every new build of your own apps asks. It stops asking once *any*
phone has sent that very file. `python/apk_play_protect_scan.py` is that other
phone: an emulator with the Play Store, without a window, that opens the APK as
a person would, taps "Scan app", waits for Google's verdict, and is switched
off. The app is neither installed nor run there, and nothing the phone does is
kept: each scan starts from the same saved state.

    apk_play_protect_scan.py some.apk
    # Google has scanned this APK, so your phone shouldn't ask to scan it.

It takes 25 to 50 seconds and 2.5 GB of memory while it runs, and gives up after
six and a half minutes at the latest. What Google gets is a stripped copy of the
APK (the phone's log calls it a "Stripped APK Bundle"): expect it to have the
code and the manifest.

## For whom it is

- **By hand or from a script**: take the emulator's slot first, so that two
  emulators never run at once:
  `agent-desk resource run emulator --reason 'Showing x.apk to Google' --timeout 5m -- ~/scripts/python/apk_play_protect_scan.py x.apk`
- **For every APK filed on the desk**: an `[[on_file]]` step in agent-desk's
  configuration runs that line by itself, and shows its sentence on the item.

The exit status is 0 when Google knows the APK now, 75 when another scan was in
the way, anything else when it does not. The last line on stdout is one sentence
for a person; stderr has the steps with their times. It needs no terminal, no
working directory and no `PATH`, and works with the Python 3.9 of macOS.

## Set up

    apk_play_protect_scan.py --setup        # once per computer, 6 min and a download
    apk_play_protect_scan.py --self-test    # a made-up app: first new to Google, then known

The setup downloads Android 16 with the Play Store (1.8 GB, checked against
Google's checksum), starts it, lets it settle, rehearses a scan with a made-up
app, and saves the state. No Google account is involved. Everything is in
`~/.cache/apk-scan` (`APK_SCAN_HOME`), about 8 GB, which may be a link to another
disk. It needs the Android SDK (`ANDROID_HOME`, or the usual place) with the
emulator, platform-tools, a platform and build-tools, and a JDK for the made-up
app.

`--refresh` starts the saved phone, gives its Play Store five minutes to update
itself, and saves it again. Run it when scans begin to fail, or every few months.

## How it knows

It reads Play Protect's own log rather than guess from the screen: `Verification
package=…, response=N`, where 9 is "never seen" and 0 or 15 "known", and then
`JIT scan response: {"verdict":"SAFE"}`. Two traps this avoids:

- Without a network Play Protect asks nothing, which looks like "known". So the
  phone's network is checked first, and its clock, which could still be at the
  day the state was saved.
- An `adb install` is let through without a check, which is why the APK is opened
  in the phone's Files app.

Any other answer counts as flagged, and is said as such.

## Out of everybody's way

- The emulator has ports of its own (5790 and 5791) and its own adb server
  (5792), so another program's `adb devices` never lists it, and an `adb` without
  `-s` keeps working.
- It stops only the emulator that it started, and returns when that one is gone.
  A small guard process stops it even if the scan itself is killed.
- A second scan waits a minute for the first, then exits 75.

After a failure, `~/.cache/apk-scan` has `last-failure.png` and `.txt` (what the
phone showed, and Play Protect's log) and `emulator.log`.

`python/tests/test_apk_play_protect_scan.py` tests all of this but Google and
the emulator themselves, in about a minute, with stand-ins for both.

## What was measured (@Opus5.6 [2026-12-29 Tue])

With made-up apps on Android 16, Play Store 45.3: a file that no phone had sent
was asked about 8 times out of 8, also as an update of an installed app with the
same key. A file that another phone had sent was installed without a question 3
times out of 3, two to ten minutes later. How long Google remembers was not
tried. There is no way to send an APK to Play Protect without a phone
([Google's guidance](https://developers.google.com/android/play-protect/warning-dev-guidance)).
