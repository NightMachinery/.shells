#!/usr/bin/python3 -I -S
"""SUDO_ASKPASS helper: pinentry-mac dialog showing the full sudo command."""
#: Installed root-owned as /usr/local/libexec/claude-askpass. It receives the
#: sudo password, so it must not run anything a user-level process can swap:
#: the interpreter is the system one in isolated mode without site packages
#: (`-I -S`, no PYTHONPATH, no user site, no .pth files), and every external
#: program is called by absolute path.
import os, subprocess, sys, unicodedata, urllib.parse

#: The dialog program. It sees the password, so point this at a root-owned
#: copy when one exists; the Homebrew path is owned by the user.
PINENTRY = "/opt/homebrew/bin/pinentry-mac"
PS = "/bin/ps"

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

def main():
    prompt = sys.argv[1] if len(sys.argv) > 1 else "Password:"

    try:
        cmd = subprocess.run([PS, "-o", "args=", "-p", str(os.getppid())],
                             capture_output=True, text=True, timeout=5).stdout
    except Exception:
        cmd = ""
    cmd = sanitize_cmd(cmd)

    desc = f"{prompt}\n\n{cmd or '(command unknown)'}"

    script = ("SETTITLE sudo\n"
              "SETPROMPT Password:\n"
              f"SETDESC {esc(desc)}\n"
              "GETPIN\nBYE\n")

    out = subprocess.run([PINENTRY], input=script, capture_output=True, text=True).stdout

    for line in out.splitlines():
        if line.startswith("D "):
            sys.stdout.write(urllib.parse.unquote(line[2:]))
            sys.exit(0)
    sys.exit(1)

if __name__ == "__main__":
    main()
