# Showing an APK to Google before a phone installs it

Android asks to "scan app" each time you open an APK that Google has never
seen, so every new build of your own apps asks. It stops asking once *any*
phone has sent that very file. `python/apk_play_protect_scan.py` is that other
phone: an emulator with the Play Store, without a window, that opens the APK as
a person would, taps "Scan app", waits for Google's verdict, and is switched
off. The app is neither installed nor run there, unless Google knows it already,
and nothing the phone does is kept: each scan starts from the same saved state.

    apk_play_protect_scan.py some.apk
    # Google has scanned this APK, so your phone shouldn't ask to scan it.

It takes 20 to 50 seconds and 2.2 GB of memory while it runs, and gives up after
six and a half minutes at the latest. What Google gets is a stripped copy of the
APK (the phone's log calls it a "Stripped APK Bundle"): the code and the manifest,
to judge by its size.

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

    apk_play_protect_scan.py --setup        # once per computer, 10 to 20 min and a download
    apk_play_protect_scan.py --self-test    # a made-up app: first new to Google, then known

The setup downloads Android 17 with the Play Store (2.3 GB, checked against
Google's checksum), starts it, waits until its Google parts have updated
themselves (20 minutes at most), rehearses a scan with a made-up app, and saves
the state. No Google account is involved. Everything is in `~/.cache/apk-scan`
(`APK_SCAN_HOME`), about 8 GB, which may be a link to another disk. It needs the
Android SDK (`ANDROID_HOME`, or the usual place) with the emulator,
platform-tools, a platform and build-tools, and a JDK for the made-up app.

`--refresh` starts the saved phone, gives its Play Store five more minutes to
update itself, and saves it again. Run it when scans begin to fail, or every few
months. If that does not help, put a newer image into the program (`IMAGE` and
the two lines under it) and run `--setup` again.

## How it knows

It reads Play Protect's own log: `Verification package=…, response=N`, where 9 is
"never seen" and 0 or 15 "known", and then `JIT scan response:
{"verdict":"SAFE"}`. On some phones the same version of the Play Store writes
neither line, so the screen counts too: the button "Scan app" means "never seen",
and "This app looks safe" a good scan. An APK that such a phone installs without a
question is not said to be known, as the screen looks the same when Google was
not asked. Traps this avoids:

- Without a network Play Protect asks nothing, which looks like "known". So the
  phone's network is checked first, and its clock, which could still be at the
  day the state was saved.
- An app with much code may be over the size that Play Protect uploads ("SAB
  upload size limit exceeded" in the log). It then lets the app through without
  a question, though Google has not seen it. The limit depends on the version of
  the Play Store, so a phone with an old one is no use: see below.
- Once a phone has asked about an APK and its scan did not come to an end, Google
  calls that APK known, but only to that phone. So such a try is remembered
  (`unfinished/`), and a second one is not taken for a success. A new build is
  another file. For the same file, make a second phone beside the usual one, as
  below.
- An upload can break off as soon as it starts (`Broken pipe`), probably because
  Android closes the connections of programs in the background and the Play Store
  has not noticed. Play Protect then offers "Try again", and the program taps
  that.
- An update of Google's services restarts the Play Store. If the phone was saved
  shortly before one, that happens in the middle of every scan. The Play Store
  then asks Google again, which now calls the APK known, and lets it through. So
  only Google's first answer counts, and the setup waits for the updates, which
  came 5 to 11 minutes after the first start. `--refresh` helps a phone that was
  saved too early.
- An `adb install` is let through without a check, which is why the APK is opened
  in the phone's Files app. It lies in Documents, because for a file in Download
  the installer asks whether whoever fetched it, here adb, may install apps.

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

## An APK whose scan broke off

Google takes a second try from another phone. This makes one beside the usual
phone, without a download, shows it the APK, and removes it. It takes 10 to 25
minutes, and needs the emulator's slot as above:

    home=~/.cache/apk-scan-second
    mkdir -p "${home}" && ln -s ~/.cache/apk-scan/sdk "${home}/sdk"
    APK_SCAN_HOME="${home}" apk_play_protect_scan.py --setup
    APK_SCAN_HOME="${home}" apk_play_protect_scan.py some.apk
    rm -r "${home}"

## What was measured (@Opus5.6 [2026-12-29 Tue])

- A file that no phone had sent was asked about 8 times out of 8, also as an
  update of an installed app with the same key. A file that another phone had
  sent was installed without a question 3 times out of 3, two to ten minutes
  later. How long Google remembers was not tried.
- With Play Store 45.3, which Android 16's image has and did not update, an app
  with 14 MB of code (compressed) was asked about; one with 18 MB was not, and
  one with 20 MB got no scan either. With 55.1, to which Android 17's image
  updated itself two minutes after its first start, apps with 18, 40 and 70 MB
  were asked about, and scanned in 4 to 14 seconds.
- There is no way to send an APK to Play Protect without a phone
  ([Google's guidance](https://developers.google.com/android/play-protect/warning-dev-guidance)).
