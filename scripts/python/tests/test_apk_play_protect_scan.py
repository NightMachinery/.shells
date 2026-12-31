"""The scan leads through Play Protect's screens, says how it ended, and never leaves its phone running.

The emulator and adb are stand-ins: a process that sleeps, and a script that answers as the phone does, one screen
further with each tap. What Google and a real phone do is for `apk_play_protect_scan.py --self-test`.
"""

import fcntl
import hashlib
import json
import os
import signal
import subprocess
import sys
import tempfile
import time
import unittest
import zipfile
from pathlib import Path

PROGRAMS = Path(__file__).resolve().parents[1]

EMULATOR = '''#!/bin/sh
echo $$ > "{home}/emulator.pid"
exec sleep {lasts}
'''

ADB = '''#!{python} -I
import json, os, pathlib, sys, time
home = pathlib.Path("{home}")
phone = json.loads((home / "phone.json").read_text())
def keep(phone):
    # At once, as the test reads it at any time.
    (home / "phone.new").write_text(json.dumps(phone))
    os.replace(home / "phone.new", home / "phone.json")
asked = " ".join(sys.argv[1:])
shows = phone["left"] or phone["screens"][min(phone["at"], len(phone["screens"]) - 1)]
if "connect" in asked:
    try: os.kill(int((home / "emulator.pid").read_text()), 0)
    except (OSError, ValueError): print("failed to connect")
    else: print("connected to localhost:5791")
elif "sys.boot_completed" in asked: print("1")
elif "ls -d /sdcard/Documents" in asked: print("/sdcard/Documents")
elif "ping" in asked: print("1 packets transmitted, 1 received, 0% packet loss, time 0ms")
elif "date +%s" in asked:
    print(int(time.time()) - phone["late"])
    keep(dict(phone, late=0))
elif "force-stop com.google.android.packageinstaller" in asked: keep(dict(phone, left=[]))
elif " push " in asked: (home / "copied").write_bytes(pathlib.Path(sys.argv[-2]).read_bytes())
elif "stat -c %s" in asked: print((home / "copied").stat().st_size)
elif "uiautomator" in asked:
    print("<hierarchy>" + "".join('<node text="%s" bounds="[%d,0][%d,10]"/>' % (text, n * 10, n * 10 + 10) for n, text in enumerate(shows)) + "</hierarchy>")
elif "input tap" in asked:
    x = int(asked.split()[-2])
    phone["tapped"].append(shows[x // 10])
    phone["at"] += 1
    keep(phone)
elif "logcat -d -v brief" in asked and not phone["quiet"]:
    if phone["at"] >= 3: print("I/Finsky  ( 99): [1] VerifyApps: Verification package=org.example.one, id=4, response=%d, upload_requested=false" % phone["response"])
    if phone["at"] >= 3 and phone["restarts"]: print("I/Finsky  ( 100): [1] VerifyApps: Verification package=org.example.one, id=4, response=15, upload_requested=false")
    if phone["at"] >= 3 and phone["big"]: print("I/Finsky  ( 99): [1] VerifyApps: SAB upload size limit exceeded. SAB size is 19613467 bytes.")
    tries = phone["at"] - 3
    if tries > 0 and phone["breaks"]: print("E/Finsky  ( 99): [1] VerifyApps: JIT scan failed")
    if tries > phone["breaks"] and phone["scan"]: print('I/Finsky  ( 99): [1] VerifyApps: JIT scan response: {{"verdict":"%s"}}' % phone["scan"])
'''

SCREENS = [["Files in Documents", "app.apk"], ["Your phone is more vulnerable to unknown apps", "Cancel", "Continue"],
           ["Install this app?", "One", "Cancel", "Install"],
           ["App scan recommended", "More details", "Scan app", "Don't install app"], ["Scanning…"]]
LOOKS_SAFE = ["This app looks safe", "One", "You can continue to install it", "Install", "Don't install"]
INSTALLED = ["App installed", "One", "Done", "Open"]
BROKEN_OFF = ["Can't complete scan", "One", "Check your internet connection and try again", "Try again", "Cancel and don't install"]


class ScanTest(unittest.TestCase):
    def setUp(self):
        folder = tempfile.TemporaryDirectory()
        self.addCleanup(folder.cleanup)
        self.home = Path(folder.name)
        (self.home / 'avd/scan.avd/snapshots/ready').mkdir(parents=True)
        self.program('sdk/platform-tools/adb', ADB.format(python=sys.executable, home=self.home))
        self.program('sdk/emulator/emulator', EMULATOR.format(home=self.home, lasts=300))
        self.apk = self.home / 'some.apk'
        self.apk.write_bytes(b'not looked at')

    def program(self, name, text):
        path = self.home / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text)
        path.chmod(0o755)

    def phone(self, response=9, scan='SAFE', late=0, left=(), big=False, breaks=0, quiet=False, restarts=False, screens=None):
        screens = screens or [*SCREENS[:4], *[BROKEN_OFF] * breaks, SCREENS[4]]
        state = dict(screens=screens, at=0, tapped=[], response=response, scan=scan, late=late, left=left, big=big, breaks=breaks,
                     quiet=quiet, restarts=restarts)
        (self.home / 'phone.json').write_text(json.dumps(state))

    def begin(self, *arguments, **constants):
        settings = ''.join(f'scan.{name} = {value}; ' for name, value in constants.items())
        program = f'import sys; sys.path.insert(0, {str(PROGRAMS)!r}); import apk_play_protect_scan as scan; {settings}sys.exit(scan.main())'
        # Nothing of the shell's but what every program has, as when a daemon starts it.
        env = {'PATH': '/usr/bin:/bin', 'HOME': os.environ['HOME'], 'APK_SCAN_HOME': str(self.home)}
        return subprocess.Popen([sys.executable, '-c', program, *map(str, arguments or [self.apk])], cwd='/', env=env, text=True,
                                stdin=subprocess.DEVNULL, stdout=subprocess.PIPE, stderr=subprocess.PIPE)

    def end(self, running):
        out, err = running.communicate(timeout=60)
        return running.returncode, out.strip().splitlines()[-1], err

    def tapped(self):
        return json.loads((self.home / 'phone.json').read_text())['tapped']

    def runs(self):
        """Whether the emulator does."""
        try:
            os.kill(int((self.home / 'emulator.pid').read_text()), 0)
        except (FileNotFoundError, ProcessLookupError):
            return False
        return True

    def wait_until(self, ask, seconds=20):
        end = time.monotonic() + seconds
        while not ask():
            self.assertLess(time.monotonic(), end)
            time.sleep(0.1)

    def test_an_apk_that_is_new_to_google_is_scanned(self):
        self.phone()
        code, said, err = self.end(self.begin())
        self.assertEqual((code, said), (0, "Google has scanned this APK, so your phone shouldn't ask to scan it."), err)
        self.assertEqual(self.tapped(), ['app.apk', 'Continue', 'Install', 'Scan app'])
        self.assertFalse(self.runs())

    def test_a_phone_that_wakes_up_in_the_past_is_given_time_to_notice(self):
        self.phone(late=86400)
        code, _, err = self.end(self.begin())
        self.assertEqual(code, 0, err)
        self.assertRegex(err, r'its clock is off by -864\d\d s\n.*ready after')

    def test_what_an_installer_from_before_still_says_is_not_in_the_way(self):
        self.phone(left=['One', 'App not installed.', 'Done'])
        code, _, err = self.end(self.begin())
        self.assertEqual(code, 0, err)

    def test_a_known_one_is_not_sent_again(self):
        for response in (0, 15):
            self.phone(response=response)
            code, said, err = self.end(self.begin())
            self.assertEqual((code, said), (0, "Google already knew this APK, so your phone shouldn't ask to scan it."), err)
            self.assertEqual(self.tapped(), ['app.apk', 'Continue', 'Install'])

    def test_what_google_does_not_like_is_said(self):
        self.phone(scan='UNSAFE')
        code, said, _ = self.end(self.begin())
        self.assertEqual((code, said), (1, "Google's scan flagged this APK (UNSAFE). Your phone may refuse to install it."))
        self.phone(response=3)
        code, said, _ = self.end(self.begin())
        self.assertEqual((code, said), (1, "Google's scan flagged this APK (answer 3). Your phone may refuse to install it."))
        self.assertFalse(self.runs())

    def test_one_that_is_too_big_for_the_scan_is_not_said_to_be_known(self):
        self.phone(big=True, screens=[*SCREENS[:3], INSTALLED])
        code, said, _ = self.end(self.begin())
        self.assertEqual((code, said), (1, "Not shown to Google: its 19 MB of code are more than Google's scan takes. Your phone may ask to scan this APK."))

    def test_a_scan_that_breaks_off_is_tried_again(self):
        self.phone(breaks=2)
        code, said, err = self.end(self.begin(LIMIT=20))
        self.assertEqual((code, said), (0, "Google has scanned this APK, so your phone shouldn't ask to scan it."), err)
        self.assertEqual(self.tapped(), ['app.apk', 'Continue', 'Install', 'Scan app', 'Try again', 'Try again'])

    def test_a_phone_that_logs_nothing_is_read_from_its_screen(self):
        self.phone(quiet=True, screens=[*SCREENS[:4], LOOKS_SAFE])
        code, said, err = self.end(self.begin(LIMIT=20))
        self.assertEqual((code, said), (0, "Google has scanned this APK, so your phone shouldn't ask to scan it."), err)
        self.assertEqual(self.tapped(), ['app.apk', 'Continue', 'Install', 'Scan app'])
        # Known to Google, or was Google not asked? The screen does not tell.
        self.phone(quiet=True, screens=[*SCREENS[:3], INSTALLED])
        code, said, err = self.end(self.begin(LIMIT=20))
        self.assertEqual((code, said), (1, 'Not shown to Google: the hidden phone installed it without asking. Your phone may ask to scan this APK.'), err)

    def test_an_answer_after_the_play_store_restarted_does_not_count(self):
        self.phone(restarts=True, screens=[*SCREENS[:3], INSTALLED])
        code, said, err = self.end(self.begin(LIMIT=12))
        self.assertEqual(code, 1, err)
        self.assertTrue(said.startswith('Not shown to Google: '), said)

    def test_an_apk_whose_scan_broke_off_is_not_said_to_be_known(self):
        self.phone(scan='')
        self.assertEqual(self.end(self.begin(LIMIT=8))[0], 1)
        for _ in range(2):
            self.phone(response=15)
            code, said, _ = self.end(self.begin())
            self.assertEqual((code, said), (1, 'Not shown to Google: an earlier try broke off, and a second one does not count for Google. '
                                               'Your phone may ask to scan this APK.'))
        # Unless Google has it scanned after all.
        self.phone()
        self.assertEqual(self.end(self.begin())[0], 0)
        self.phone(response=15)
        self.assertEqual(self.end(self.begin())[0], 0)

    def test_a_second_scan_waits_for_its_turn_and_gives_up(self):
        self.phone()
        with open(self.home / 'lock', 'w') as lock:
            fcntl.flock(lock, fcntl.LOCK_EX)
            code, said, _ = self.end(self.begin(PATIENCE=1))
        self.assertEqual(code, 75)
        self.assertIn('another scan was still running', said)
        self.assertFalse(self.runs())

    def test_the_phone_is_off_when_it_is_stopped_or_too_slow(self):
        self.phone(scan='')
        running = self.begin()
        self.wait_until(lambda: 'Scan app' in self.tapped())
        self.assertTrue(self.runs())
        running.send_signal(signal.SIGTERM)
        self.assertEqual(self.end(running)[:2], (1, 'Not shown to Google: it was stopped. Your phone may ask to scan this APK.'))
        self.assertFalse(self.runs())

        self.phone(scan='')
        self.assertEqual(self.end(self.begin(LIMIT=6))[:2], (1, 'Not shown to Google: it took too long. Your phone may ask to scan this APK.'))
        self.assertFalse(self.runs())

    def test_the_phone_is_off_when_the_scan_is_killed(self):
        self.phone(scan='')
        running = self.begin()
        self.wait_until(lambda: 'Scan app' in self.tapped())
        running.kill()
        running.communicate()
        self.wait_until(lambda: not self.runs())

    def test_a_phone_that_crashes_is_not_waited_for(self):
        self.phone(scan='')
        running = self.begin()
        self.wait_until(lambda: 'Scan app' in self.tapped())
        os.kill(int((self.home / 'emulator.pid').read_text()), signal.SIGKILL)
        begun = time.monotonic()
        code, said, _ = self.end(running)
        self.assertEqual(code, 1)
        self.assertIn('the hidden phone ended by itself', said)
        self.assertLess(time.monotonic() - begun, 10)

    def test_the_phones_system_is_taken_only_when_it_is_what_google_lists(self):
        archive = self.home / 'listed.zip'
        with zipfile.ZipFile(archive, 'w') as listed:
            listed.writestr('arm64/system.img', 'not looked at')
        image = self.home / 'sdk/images/one/arm64'
        program = f'import sys; sys.path.insert(0, {str(PROGRAMS)!r}); import apk_play_protect_scan as scan; ' \
                  f'scan.IMAGE = "images/one/arm64"; scan.IMAGE_URL = {archive.as_uri()!r}; scan.IMAGE_SHA1 = sys.argv[1]; scan.get_image()'

        def get(digest):
            return subprocess.run([sys.executable, '-c', program, digest], env={'PATH': '/usr/bin:/bin', 'APK_SCAN_HOME': str(self.home)},
                                  capture_output=True, text=True)

        self.assertIn('not what Google lists', get('0' * 40).stderr)
        self.assertFalse(image.exists())
        done = get(hashlib.sha1(archive.read_bytes()).hexdigest())
        self.assertEqual(done.returncode, 0, done.stderr)
        self.assertEqual((image / 'system.img').read_text(), 'not looked at')

    def test_what_went_wrong_is_said(self):
        self.phone()
        self.program('sdk/emulator/emulator', EMULATOR.format(home=self.home, lasts=0))
        code, said, _ = self.end(self.begin())
        self.assertEqual(code, 1)
        self.assertIn('the hidden phone ended by itself', said)
        code, said, _ = self.end(self.begin(self.home / 'gone.apk'))
        self.assertEqual((code, said), (1, 'Not shown to Google: there is no such file. Your phone may ask to scan this APK.'))


if __name__ == '__main__':
    unittest.main()
