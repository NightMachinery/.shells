#!/usr/bin/env python3
"""Shows an APK to Google on a hidden Android phone, so that a real phone installs it without asking to "scan app".

Play Protect asks that for every APK Google has never seen, and no longer once any phone has sent it. The hidden
phone is an emulator with the Play Store. It starts from a saved state, opens the APK as a person would, taps
"Scan app", and is switched off. Nothing it does is kept, and the app is neither installed nor run.

    apk_play_protect_scan.py APK           show it to Google (about 40 s)
    apk_play_protect_scan.py --setup       make the hidden phone, once per computer
    apk_play_protect_scan.py --refresh     let the hidden phone update itself, and save it like that
    apk_play_protect_scan.py --self-test   scan a made-up app twice: new to Google, then known

Exit status: 0 when Google knows the APK now, 75 when another scan was in the way, anything else when it does not.
The last line on stdout is one sentence for a person. See docs/apk-play-protect-scan.md.
"""
import argparse
import base64
import contextlib
import fcntl
import hashlib
import json
import os
import pathlib
import re
import shutil
import signal
import socket
import subprocess
import sys
import tempfile
import time
import urllib.request
from xml.etree import ElementTree

# Works with the Python that macOS brings, 3.9.

HOME = pathlib.Path(os.environ.get("APK_SCAN_HOME") or "~/.cache/apk-scan").expanduser()
SDK = pathlib.Path(
    os.environ.get("ANDROID_HOME") or ("~/Library/Android/sdk" if sys.platform == "darwin" else "~/Android/Sdk")
).expanduser()

AVD = "scan"
SAVED = "ready"
MEMORY_MB = 2048
# A recent one: its Play Store updates itself within minutes. That of Android 16's image stayed at one from 2025, which does
# not scan an app with more than 15 MB or so of code.
IMAGE = "system-images/android-37.2/google_apis_playstore/arm64-v8a"
IMAGE_URL = "https://dl.google.com/android/repository/sys-img/google_apis_playstore/arm64-v8a-37.2_r08.zip"
IMAGE_SHA1 = "b8a193f175c25f0bd2041380a23999ca66c182b5"

# Outside the range that adb looks through, and with an adb server of its own: other programs' `adb` never meets this phone.
CONSOLE, ADBD, ADB_SERVER = 5790, 5791, 5792

FILES = "com.google.android.documentsui"
INSTALLER = "com.google.android.packageinstaller"
FILE = "app.apk"
# Not in Download: for a file there the installer asks whether the one who fetched it may install apps, and adb may not.
FOLDER = "/sdcard/Documents"
OPEN_FOLDER = "am start -a android.intent.action.VIEW -t vnd.android.document/directory " \
              "-d content://com.android.externalstorage.documents/document/primary%3ADocuments"
ON_PHONE = f"{FOLDER}/{FILE}"

# What Play Protect writes to the log: its verdict on the file, and that of the scan. On some phones it writes neither, though
# the version is the same, so what it shows counts as well.
VERDICT = re.compile(r"VerifyApps: Verification package=([\w.]+), id=\d+, response=(\d+)")
SCANNED = re.compile(r"VerifyApps: JIT scan response: (\{.*\})")
TOO_BIG = re.compile(r"VerifyApps: SAB upload size limit exceeded. SAB size is (\d+)")
NEVER_SEEN = 9
KNOWN = (0, 15)
SCAN, LOOKS_SAFE, INSTALLED = "Scan app", "This app looks safe", "App installed"

#: The longest that everything may take, but for what comes after a failure: up to 45 s to keep what the phone showed, and
#: up to 30 s to switch it off.
LIMIT = 300
SETUP_LIMIT = 3600
#: How long another scan is waited for.
PATIENCE = 60


class Failed(Exception):
    """Google was not shown the APK."""


class Stopped(Failed):
    """By whoever started this, who does not wait long."""


class Flagged(Exception):
    """Google was, and does not like it."""


class Busy(Exception):
    """Another scan has the hidden phone."""


def note(text):
    print(f"{time.strftime('%H:%M:%S')} {text}", file=sys.stderr, flush=True)


def until(ask, seconds, why, pause=0.5):
    """What `ask` says as soon as that is something."""
    end = time.monotonic() + seconds
    while True:
        answer = ask()
        if answer:
            return answer
        if time.monotonic() > end:
            raise Failed(why)
        time.sleep(pause)


# Stops the phone should this program be killed: it reads until the program's end of the pipe is closed.
GUARD = """
import os, signal, sys, time
if not sys.stdin.read():
    for number, pause in ((signal.SIGTERM, 10), (signal.SIGKILL, 0)):
        try: os.killpg(int(sys.argv[1]), number)
        except OSError: break
        time.sleep(pause)
"""


class Phone:
    def __init__(self):
        self.process = None
        self.guard = None
        self.env = {
            **os.environ,
            "ANDROID_HOME": str(HOME / "sdk"),
            "ANDROID_SDK_ROOT": str(HOME / "sdk"),
            "ANDROID_AVD_HOME": str(HOME / "avd"),
            "ANDROID_ADB_SERVER_PORT": str(ADB_SERVER),
        }

    def start(self, *options, seconds):
        begun = time.monotonic()
        with open(HOME / "emulator.log", "w") as log:
            self.process = subprocess.Popen(
                [str(HOME / "sdk/emulator/emulator"), "-avd", AVD, "-ports", f"{CONSOLE},{ADBD}", "-no-window", "-no-audio",
                 "-no-boot-anim", "-gpu", "host", "-memory", str(MEMORY_MB), "-cores", "2", *options],
                env=self.env, stdin=subprocess.DEVNULL, stdout=log, stderr=subprocess.STDOUT, start_new_session=True,
            )
        self.guard = subprocess.Popen(
            [sys.executable, "-I", "-c", GUARD, str(self.process.pid)], stdin=subprocess.PIPE, start_new_session=True
        )

        def started():
            self.must_run()
            if "connected" not in self.adb("connect", f"localhost:{ADBD}", device=False):
                return False
            return self.shell("getprop sys.boot_completed").strip() == "1"

        until(started, seconds, f"the hidden phone did not start within {seconds} s")
        until(lambda: self.shell(f"mkdir -p {FOLDER} && ls -d {FOLDER}").startswith(FOLDER), 60, "the hidden phone's storage was not ready")
        # Other programs fill the log within seconds, and what Play Protect writes must still be there when it is looked for.
        self.shell("logcat -G 16M")
        # Without a network Play Protect asks nothing, which would look as if it knew the APK.
        until(lambda: " 0% packet loss" in self.shell("ping -c 1 -W 3 www.google.com"), 60, "the hidden phone had no network")
        # It wakes up at the time it was saved, when Google's certificates of today may not be valid yet.
        until(self.knows_the_time, 60, "the hidden phone's clock was wrong", pause=2)
        note(f"the hidden phone is ready after {time.monotonic() - begun:.0f} s")

    def must_run(self):
        if self.process.poll() is not None:
            raise Failed(f"the hidden phone ended by itself (see {HOME / 'emulator.log'})")

    def knows_the_time(self):
        said = self.shell("date +%s").strip()
        off = int(said) - time.time() if said.isdigit() else 0
        if said.isdigit() and abs(off) < 60:
            return True
        note(f"its clock is off by {off:.0f} s")
        return False

    def adb(self, *arguments, device=True, seconds=60):
        """What it prints; nothing when it takes too long, which a phone under load does now and then."""
        if device:
            self.must_run()
        command = [str(HOME / "sdk/platform-tools/adb"), *(["-s", f"localhost:{ADBD}"] if device else []), *arguments]
        with contextlib.suppress(subprocess.TimeoutExpired):
            done = subprocess.run(command, env=self.env, stdin=subprocess.DEVNULL, capture_output=True, timeout=seconds)
            return done.stdout.decode("utf-8", "replace")
        return ""

    def shell(self, command, seconds=60):
        return self.adb("shell", command, seconds=seconds)

    def console(self, command, seconds):
        """Asks the emulator itself."""
        token = pathlib.Path("~/.emulator_console_auth_token").expanduser().read_text().strip()
        with socket.create_connection(("localhost", CONSOLE), timeout=seconds) as link, link.makefile("rw", newline="\r\n") as lines:
            def answer():
                for line in lines:
                    if line.startswith(("OK", "KO")):
                        return line.strip()
                raise Failed("the emulator hung up")

            answer()
            for asked in (f"auth {token}", command):
                lines.write(asked + "\n")
                lines.flush()
                said = answer()
                if said != "OK":
                    raise Failed(f"the emulator refused to {command}: {said}")

    def screen(self, seconds=60):
        """The texts on the screen, each with the middle of where it is."""
        dump = "/data/local/tmp/ui.xml"
        xml = self.shell(f"rm -f {dump}; uiautomator dump {dump} >/dev/null 2>&1; cat {dump}", seconds)
        found = []
        with contextlib.suppress(ElementTree.ParseError):
            for node in ElementTree.fromstring(xml[xml.find("<"):] or "<none/>").iter("node"):
                text = node.get("text") or node.get("content-desc")
                if text:
                    left, top, right, bottom = map(int, re.findall(r"-?\d+", node.get("bounds")))
                    found.append((text, (left + right) // 2, (top + bottom) // 2))
        return found

    def press(self, *texts, seen=None):
        """Taps the first of `texts` that shows, or did when `seen` was asked for. False when none does."""
        seen = seen or self.screen()
        for text, x, y in seen:
            if text in texts:
                self.shell(f"input tap {x} {y}")
                note(f"tapped {text}")
                return True
        # A phone that has only just started may be too slow for itself.
        for text, x, y in seen:
            if text == "Wait":
                self.shell(f"input tap {x} {y}")
        return False

    def tap(self, *texts, seconds, why):
        until(lambda: self.press(*texts), seconds, why)

    def logged(self, pattern):
        """The first that Play Protect wrote that is like `pattern`. Later ones may be about the same APK, after a restart."""
        found = pattern.findall(self.shell("logcat -d -v brief -s Finsky"))
        return found[0] if found else None

    def keep_failure(self):
        """What the phone showed and wrote last, to see what went wrong."""
        if self.process is None or self.process.poll() is not None:
            return
        texts = "\n".join(text for text, _, _ in self.screen(15))
        log = self.shell("logcat -d -v time -s Finsky | grep -v 'STU: Failed' | tail -n 400", 15)
        (HOME / "last-failure.txt").write_text(f"{texts}\n\n{log}", encoding="utf-8")
        with contextlib.suppress(subprocess.TimeoutExpired), open(HOME / "last-failure.png", "wb") as picture:
            command = [str(HOME / "sdk/platform-tools/adb"), "-s", f"localhost:{ADBD}", "exec-out", "screencap", "-p"]
            subprocess.run(command, env=self.env, stdin=subprocess.DEVNULL, stdout=picture, timeout=15)
        note(f"what it showed is in {HOME / 'last-failure.txt'} and .png")

    def stop(self):
        """Returns when it is gone."""
        if self.process is None:
            return
        for number in (signal.SIGTERM, signal.SIGKILL):
            with contextlib.suppress(ProcessLookupError, PermissionError):
                os.killpg(self.process.pid, number)
            with contextlib.suppress(subprocess.TimeoutExpired):
                self.process.wait(10)
                break
        self.adb("kill-server", device=False, seconds=5)
        with contextlib.suppress(BrokenPipeError, subprocess.TimeoutExpired):
            self.guard.communicate(b"done", timeout=5)
        self.process = None
        note("the hidden phone is off")


def show_to_google(phone, apk):
    """Has Play Protect look at `apk`. True when it was new to Google."""
    phone.adb("push", str(apk), ON_PHONE, seconds=120)
    if phone.shell(f"stat -c %s {ON_PHONE}").strip() != str(apk.stat().st_size):
        raise Failed("the APK could not be copied to the hidden phone")
    phone.shell(f"am broadcast -a android.intent.action.MEDIA_SCANNER_SCAN_FILE -d file://{ON_PHONE}")
    phone.shell(f"logcat -c; am force-stop {INSTALLER}; am force-stop {FILES}; {OPEN_FOLDER}")
    phone.tap(FILE, seconds=40, why="the APK did not show up on the hidden phone")

    def answered():
        """Goes past what the installer asks first, such as whether to continue with an unknown app."""
        if answer := phone.logged(VERDICT):
            return answer
        seen = phone.screen()
        shown = [text for text, _, _ in seen]
        if SCAN in shown:
            return "the APK", NEVER_SEEN
        if INSTALLED in shown:
            if answer := phone.logged(VERDICT):
                return answer
            # Because Google knows it, or because Google was not asked.
            raise Failed("the hidden phone installed it without asking")
        phone.press("Continue", "Install", "Update", seen=seen)
        return None

    # Asked again about an APK whose scan did not come to its end, Google calls it known, though to this phone alone.
    mark = HOME / "unfinished" / hashlib.sha256(apk.read_bytes()).hexdigest()
    tried_before = mark.exists()
    mark.parent.mkdir(exist_ok=True)
    mark.touch()
    package, response = until(answered, 90, "the hidden phone did not get to ask Google")
    note(f"Google's answer on {package}: {response}")
    if int(response) in KNOWN:
        if tried_before:
            raise Failed("an earlier try broke off, and a second one does not count for Google")
        mark.unlink()
        return False
    if int(response) != NEVER_SEEN:
        raise Flagged(f"answer {response}")

    def scanning():
        if size := phone.logged(TOO_BIG):
            raise Failed(f"its {int(size) // 1_000_000} MB of code are more than Google's scan takes")
        return phone.press(SCAN)

    def scanned():
        if said := phone.logged(SCANNED):
            return str(json.loads(said).get("verdict"))
        seen = phone.screen()
        if LOOKS_SAFE in [text for text, _, _ in seen]:
            return "SAFE"
        # The upload can break off, as Android closes the connections of programs in the background, and the Play Store may
        # not have noticed. The phone then shows "Can't complete scan", and this button.
        phone.press("Try again", seen=seen)
        return None

    until(scanning, 40, "the question to scan the app did not come")
    verdict = until(scanned, 150, "the scan did not end")
    note(f"Google's scan: {verdict}")
    if verdict != "SAFE":
        raise Flagged(verdict)
    mark.unlink()
    return True


@contextlib.contextmanager
def hidden_phone(*options, seconds):
    """The phone, for one at a time, and off afterwards."""
    with open(HOME / "lock", "w") as lock:
        end = time.monotonic() + PATIENCE
        while True:
            try:
                fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
                break
            except BlockingIOError:
                if time.monotonic() > end:
                    raise Busy() from None
                time.sleep(1)
        phone = Phone()
        try:
            phone.start(*options, seconds=seconds)
            yield phone
        except Stopped:
            raise
        except (Failed, Flagged):
            phone.keep_failure()
            raise
        finally:
            signal.alarm(0)
            phone.stop()


def from_saved_state():
    if not (HOME / "avd" / f"{AVD}.avd" / "snapshots" / SAVED).is_dir():
        raise Failed("there is no hidden phone on this computer yet (run --setup)")
    return hidden_phone("-snapshot", SAVED, "-no-snapshot-save", "-force-snapshot-load", seconds=120)


def scan(apk):
    with from_saved_state() as phone:
        return show_to_google(phone, apk)


# --- Making the phone ---


def made_up_apk(folder, megabytes=70):
    """An app that nobody has seen, with as much code as a big one: random texts, of which no two are alike."""
    tools = max((SDK / "build-tools").iterdir(), key=lambda path: [int(number) for number in re.findall(r"\d+", path.name)])
    library = max((SDK / "platforms").glob("android-*/android.jar"), key=lambda path: [int(number) for number in re.findall(r"\d+", path.parent.name)])
    folder = pathlib.Path(folder)

    def run(*command):
        done = subprocess.run([str(part) for part in command], cwd=folder, capture_output=True, text=True, stdin=subprocess.DEVNULL)
        if done.returncode:
            raise Failed(f"no made-up app: {done.stderr.strip()[-300:]}")

    (folder / "AndroidManifest.xml").write_text(
        '<manifest xmlns:android="http://schemas.android.com/apk/res/android" package="org.example.madeup" android:versionCode="1">'
        '<uses-sdk android:minSdkVersion="26" android:targetSdkVersion="36"/><application android:label="Made up">'
        '<activity android:name=".Main" android:exported="true"><intent-filter><action android:name="android.intent.action.MAIN"/>'
        '<category android:name="android.intent.category.LAUNCHER"/></intent-filter></activity></application></manifest>'
    )
    (folder / "Main.java").write_text("package org.example.madeup;\npublic class Main extends android.app.Activity {}\n")
    # Each text takes 45,000 bytes in the APK: letters for random bytes, which no packing makes smaller than those.
    for number in range(megabytes * 1_000_000 // 45_000 // 8 + 1):
        texts = "".join(f'String T{n} = "{base64.b64encode(os.urandom(45_000)).decode()}";\n' for n in range(8))
        (folder / f"Texts{number}.java").write_text(f"package org.example.madeup;\ninterface Texts{number} {{\n{texts}}}\n")
    run(tools / "aapt2", "link", "-I", library, "--manifest", "AndroidManifest.xml", "-o", "bare.apk")
    run("javac", "-source", "11", "-target", "11", "-nowarn", "-Xlint:-options", "-classpath", library, "-d", "classes", *folder.glob("*.java"))
    run(tools / "d8", "--min-api", "26", "--lib", library, "--output", ".", *folder.glob("classes/org/example/madeup/*.class"))
    run("zip", "-q", "bare.apk", *(dex.name for dex in folder.glob("classes*.dex")))
    run(tools / "zipalign", "-f", "4", "bare.apk", "aligned.apk")
    run("keytool", "-genkeypair", "-keystore", "key.jks", "-storepass", "madeup", "-alias", "key", "-keyalg", "EC", "-groupname",
        "secp256r1", "-validity", "3650", "-dname", "CN=Made up")
    run(tools / "apksigner", "sign", "--ks", "key.jks", "--ks-pass", "pass:madeup", "--out", "madeup.apk", "aligned.apk")
    return folder / "madeup.apk"


def get_image():
    place = HOME / "sdk" / IMAGE
    if place.is_dir():
        return
    # In place only when it is whole.
    with tempfile.TemporaryDirectory(dir=HOME) as folder:
        archive = pathlib.Path(folder) / "image.zip"
        note("downloading the phone's system (2.3 GB)")
        urllib.request.urlretrieve(IMAGE_URL, archive)
        digest = hashlib.sha1()
        with open(archive, "rb") as file:
            for block in iter(lambda: file.read(1 << 20), b""):
                digest.update(block)
        if digest.hexdigest() != IMAGE_SHA1:
            raise Failed(f"the download is not what Google lists: {digest.hexdigest()}")
        # Not zipfile, which would lose the files' modes.
        subprocess.run(["unzip", "-q", "-d", folder, str(archive)], check=True)
        place.parent.mkdir(parents=True, exist_ok=True)
        (pathlib.Path(folder) / place.name).rename(place)


def make_phone():
    """Its files; the emulator, adb and the platforms are the computer's own."""
    get_image()
    for part in ("emulator", "platform-tools", "platforms"):
        if not (HOME / "sdk" / part).exists():
            (HOME / "sdk" / part).symlink_to(SDK / part)
    folder = HOME / "avd" / f"{AVD}.avd"
    shutil.rmtree(folder, ignore_errors=True)
    folder.mkdir(parents=True)
    (HOME / "avd" / f"{AVD}.ini").write_text(f"avd.ini.encoding=UTF-8\npath={folder}\ntarget={IMAGE.split('/')[1]}\n")
    settings = {
        "avd.ini.encoding": "UTF-8", "AvdId": AVD, "PlayStore.enabled": "yes", "abi.type": "arm64-v8a", "hw.cpu.arch": "arm64",
        "hw.cpu.ncore": 2, "hw.ramSize": MEMORY_MB, "disk.dataPartition.size": "6G", "hw.gpu.enabled": "yes", "hw.gpu.mode": "host",
        "hw.lcd.width": 720, "hw.lcd.height": 1280, "hw.lcd.density": 320, "hw.keyboard": "yes", "hw.camera.back": "none",
        "hw.camera.front": "none", "hw.mainKeys": "no", "hw.sdCard": "no", "image.sysdir.1": f"{IMAGE}/",
        "tag.id": "google_apis_playstore", "tag.display": "Google Play",
    }
    (folder / "config.ini").write_text("".join(f"{key}={value}\n" for key, value in settings.items()))


def updated(phone):
    """Whether the phone has newer Google parts than it came with."""
    return all("/data/app/" in phone.shell(f"pm path {package}") for package in ("com.android.vending", "com.google.android.gms"))


def settle_and_save(phone, seconds):
    """Lets the phone update its Google parts, rehearses a scan, and keeps the state it is in then."""
    phone.shell(
        "svc power stayon true; wm dismiss-keyguard; for scale in window_animation transition_animation animator_duration; "
        "do settings put global ${scale}_scale 0; done"
    )
    # They update themselves within five to eleven minutes of the first start. Were the phone saved just before that, the update
    # would come in the middle of every scan, and with it a restart of the Play Store.
    begun = time.monotonic()
    while not updated(phone) and time.monotonic() - begun < 1200:
        time.sleep(5)
    note(f"its Google parts {'are up to date' if updated(phone) else 'have not updated themselves'} after {time.monotonic() - begun:.0f} s")
    note(f"letting it settle for {seconds} s")
    time.sleep(seconds)
    for package in ("com.android.vending", "com.google.android.gms"):
        note(f"{package}: {phone.shell(f'dumpsys package {package} | grep -m1 versionName').strip()}")
    with tempfile.TemporaryDirectory(dir=HOME) as folder:
        if not show_to_google(phone, made_up_apk(folder)):
            raise Failed("the rehearsal went wrong: Google says it knows an app that was only just made up")
    # To the installer's end: its last words would else be in the saved state, and come up in the middle of a scan.
    phone.tap("Don't install", "Don’t install", "Cancel", seconds=20, why="the rehearsal's last question did not come")
    phone.tap("Close", "Done", seconds=60, why="the rehearsal did not end")
    phone.shell(f"rm -f {ON_PHONE}; am force-stop {INSTALLER}; am force-stop {FILES}; input keyevent KEYCODE_HOME; logcat -c")
    time.sleep(5)
    phone.console(f"avd snapshot save {SAVED}", seconds=120)
    note("saved")


def setup():
    make_phone()
    with hidden_phone("-no-snapshot", "-wipe-data", seconds=300) as phone:
        settle_and_save(phone, 120)


def refresh():
    with from_saved_state() as phone:
        settle_and_save(phone, 300)


def self_test():
    with tempfile.TemporaryDirectory(dir=HOME) as folder:
        apk = made_up_apk(folder)
        for new in (True, False):
            begun = time.monotonic()
            if scan(apk) != new:
                raise Failed(f"a made-up app should be {'new to' if new else 'known by'} Google by now, and is not")
            note(f"{'new' if new else 'known'}, as it should be, after {time.monotonic() - begun:.0f} s")
            signal.alarm(LIMIT)


# --- The command ---


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    what = parser.add_mutually_exclusive_group(required=True)
    what.add_argument("apk", nargs="?", type=pathlib.Path)
    for name in ("setup", "refresh", "self-test"):
        what.add_argument(f"--{name}", action="store_true")
    asked = parser.parse_args()

    def give_up(number, _):
        # Only once: what follows switches the phone off.
        for each in (signal.SIGTERM, signal.SIGINT, signal.SIGHUP, signal.SIGALRM):
            signal.signal(each, signal.SIG_IGN)
        raise Failed("it took too long") if number == signal.SIGALRM else Stopped("it was stopped")

    for number in (signal.SIGTERM, signal.SIGINT, signal.SIGHUP, signal.SIGALRM):
        signal.signal(number, give_up)
    signal.alarm(SETUP_LIMIT if asked.setup or asked.refresh else LIMIT)
    HOME.mkdir(parents=True, exist_ok=True)

    if asked.apk is None:
        try:
            (setup if asked.setup else refresh if asked.refresh else self_test)()
        except (Failed, Flagged, Busy) as problem:
            sys.exit(f"It did not work: {str(problem) or 'another scan was running'}.")
        print("The hidden phone works.")
        return 0

    try:
        if not asked.apk.is_file():
            raise Failed("there is no such file")
        new = scan(asked.apk.resolve())
    except Busy:
        print("Not shown to Google: another scan was still running. Your phone may ask to scan this APK.")
        return 75
    except Flagged as problem:
        print(f"Google's scan flagged this APK ({problem}). Your phone may refuse to install it.")
        return 1
    except Failed as problem:
        print(f"Not shown to Google: {problem}. Your phone may ask to scan this APK.")
        return 1
    print("Google " + ("has scanned" if new else "already knew") + " this APK, so your phone shouldn't ask to scan it.")
    return 0


if __name__ == "__main__":
    sys.exit(main())
