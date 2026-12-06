#!/Library/Developer/CommandLineTools/usr/bin/python3 -I -S
"""SUDO_ASKPASS helper: Touch ID if set up, else a password dialog (pinentry-mac, else osascript), showing the sudo command."""
#: Installed root-owned as /usr/local/libexec/claude-askpass. It receives the
#: sudo password, so it must not run anything a user-level process can swap:
#: the interpreter is the root-owned Command Line Tools python (not
#: /usr/bin/python3, an xcrun shim that honours DEVELOPER_DIR) in isolated mode without site packages
#: (`-I -S`, no PYTHONPATH, no user site, no .pth files), and every external
#: program is called by absolute path.
import os, subprocess, sys, unicodedata, urllib.parse

#: The dialog program sees the password, so it must be a root-owned copy:
#: the Homebrew pinentry-mac is owned by the user, and anything running as
#: the user could swap it. Without the copy we fall back to an AppleScript
#: dialog run by the system osascript, never to the Homebrew one.
PINENTRY = "/usr/local/libexec/pinentry-mac.app/Contents/MacOS/pinentry-mac"
#: Tried first when installed: Touch ID, with the command in the sheet, then
#: the password from the keychain (swift/claude_askpass_touchid.swift). We
#: exec into it rather than run it, so its parent is sudo and no process of
#: ours holds its output; it checks both. It execs back into this script
#: with --no-touchid when it cannot be used.
TOUCHID = "/usr/local/libexec/claude-askpass-touchid"
OSASCRIPT = "/usr/bin/osascript"
PS = "/bin/ps"

#: The text arrives as an argument (item 2; item 1 is a fixed word, so that
#: a text starting with `-' is not read as an osascript option). It is never
#: spliced into the script's source, so it cannot be AppleScript code.
OSASCRIPT_LINES = (
    "on run argv",
    'set r to display dialog (item 2 of argv) with title "sudo" '
    'default answer "" with hidden answer buttons {"Cancel", "OK"} '
    'default button "OK" cancel button "Cancel" with icon caution',
    "return text returned of r",
    "end run",
)

#: The command shown in the dialog is cut to this many characters. A longer
#: one keeps its start and its end, with a marker saying how much was left out.
CMD_MAX_CHARS = 600
CMD_TAIL_CHARS = 150

def esc(s):
    return "".join(f"%{ord(c):02X}" if c in "%\r\n" else c for c in s)

def sanitize_cmd(cmd, max_chars=CMD_MAX_CHARS, tail_chars=CMD_TAIL_CHARS):
    """One line, no control or format characters, at most about MAX_CHARS.

    A crafted command could otherwise push its real payload out of view with
    newlines, carriage returns or bidi overrides, or hide it after padding."""
    chars = []
    for c in cmd:
        if c.isspace() or unicodedata.category(c).startswith("C"):
            chars.append(" ")
        else:
            chars.append(c)
    flat = " ".join("".join(chars).split())
    if len(flat) > max_chars:
        head = flat[:max_chars - tail_chars]
        tail = flat[-tail_chars:]
        omitted = len(flat) - len(head) - len(tail)
        flat = f"{head} [... {omitted} characters not shown ...] {tail}"
    return flat

def osascript_argv(desc):
    argv = [OSASCRIPT]
    for line in OSASCRIPT_LINES:
        argv += ["-e", line]
    return argv + ["askpass", desc]

def ask_pinentry(desc):
    script = ("SETTITLE sudo\n"
              "SETPROMPT Password:\n"
              f"SETDESC {esc(desc)}\n"
              "GETPIN\nBYE\n")
    out = subprocess.run([PINENTRY], input=script, capture_output=True, text=True).stdout
    for line in out.splitlines():
        if line.startswith("D "):
            return urllib.parse.unquote(line[2:])
    return None

def ask_osascript(desc):
    res = subprocess.run(osascript_argv(desc), capture_output=True, text=True)
    if res.returncode != 0:
        return None
    #: osascript ends its output with one newline of its own.
    out = res.stdout
    return out[:-1] if out.endswith("\n") else out

def main():
    args = sys.argv[1:]
    no_touchid = bool(args) and args[0] == "--no-touchid"
    if no_touchid:
        args = args[1:]
    prompt = args[0] if args else "Password:"

    if not no_touchid and os.access(TOUCHID, os.X_OK):
        try:
            os.execv(TOUCHID, [TOUCHID, "askpass", prompt])
        except OSError:
            pass

    try:
        cmd = subprocess.run([PS, "-o", "args=", "-p", str(os.getppid())],
                             capture_output=True, text=True, timeout=5).stdout
    except Exception:
        cmd = ""
    cmd = sanitize_cmd(cmd)

    desc = f"{prompt}\n\n{cmd or '(command unknown)'}"

    if os.access(PINENTRY, os.X_OK):
        pin = ask_pinentry(desc)
    else:
        pin = ask_osascript(desc)

    if pin is None:
        sys.exit(1)
    sys.stdout.write(pin)
    sys.exit(0)

if __name__ == "__main__":
    main()
