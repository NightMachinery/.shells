#!/usr/bin/env bash
# Second SSH server for hybrid post-quantum keys: Homebrew's OpenSSH, run as the
# login user (no root), port 7122, public keys only. Safe to run again.
# With --refresh-only the running server is not restarted at the end.
set -euo pipefail
port=7122
here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
pre=/home/linuxbrew/.linuxbrew/opt/openssh
dir=$HOME/.sshd-hybrid  # not under ~/.config: group-writable on eva, which sshd refuses
uid=$(id -u)
mkdir -p "$dir" "$HOME/.config/systemd/user"; chmod 700 "$dir"
for t in ssh-mldsa44-ed25519:mldsa44_ed25519: ecdsa:ecdsa:384; do
  IFS=: read -r type name bits <<<"$t"
  [ -f "$dir/host_$name" ] || "$pre/bin/ssh-keygen" -q -t "$type" ${bits:+-b "$bits"} -N '' -C "$(hostname)-7122" -f "$dir/host_$name"
done
touch "$dir/authorized_keys"; chmod 600 "$dir/authorized_keys"
cat > "$dir/sshd_config" <<C
# Written by install-sshd-hybrid.sh. Restart: systemctl --user restart sshd-hybrid
Port $port
HostKey $dir/host_mldsa44_ed25519
HostKey $dir/host_ecdsa
PidFile none
AllowUsers $(id -un)
AuthorizedKeysFile $dir/authorized_keys
AuthenticationMethods publickey
PubkeyAcceptedAlgorithms ssh-mldsa44-ed25519,ecdsa-sha2-nistp384
KexAlgorithms mlkem768x25519-sha256,sntrup761x25519-sha512,sntrup761x25519-sha512@openssh.com
PasswordAuthentication no
KbdInteractiveAuthentication no
UsePAM no
MaxAuthTries 6
LoginGraceTime 30
X11Forwarding no
PrintMotd no
AcceptEnv LANG LC_*
SetEnv XDG_RUNTIME_DIR=/run/user/$uid DBUS_SESSION_BUS_ADDRESS=unix:path=/run/user/$uid/bus PATH=/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/sbin:/bin:/usr/games:/usr/local/games:/snap/bin
Subsystem sftp internal-sftp
C
cat > "$HOME/.config/systemd/user/sshd-hybrid.service" <<C
[Unit]
Description=SSH server for hybrid post-quantum keys (port $port)

[Service]
ExecStartPre=$pre/sbin/sshd -t -f $dir/sshd_config
ExecStart=$pre/sbin/sshd -D -e -f $dir/sshd_config
# Restarting the server must not end open sessions or what they started.
KillMode=process
OOMPolicy=continue
Restart=always
RestartSec=5

[Install]
WantedBy=default.target
C
# Homebrew upgrades break the running server for new logins: restart it then.
install -m 755 "$here/sshd-hybrid-refresh" "$dir/sshd-hybrid-refresh"
cat > "$HOME/.config/systemd/user/sshd-hybrid-refresh.service" <<C
[Unit]
Description=Restart sshd-hybrid after a Homebrew upgrade of OpenSSH
StartLimitIntervalSec=0

[Service]
Type=oneshot
# Homebrew changes many links in a row; look once it has settled.
ExecStartPre=/bin/sleep 10
ExecStart=$dir/sshd-hybrid-refresh
C
cat > "$HOME/.config/systemd/user/sshd-hybrid-refresh.path" <<C
[Unit]
Description=Watch Homebrew's packages for a new OpenSSH

[Path]
PathChanged=${pre%/*}

[Install]
WantedBy=default.target
C
cat > "$HOME/.config/systemd/user/sshd-hybrid-refresh.timer" <<C
[Unit]
Description=Hourly check that sshd-hybrid accepts new connections

[Timer]
OnBootSec=10min
OnUnitActiveSec=1h

[Install]
WantedBy=timers.target
C
"$pre/sbin/sshd" -t -f "$dir/sshd_config"
systemctl --user daemon-reload
systemctl --user enable --now sshd-hybrid-refresh.path sshd-hybrid-refresh.timer 2>&1
if [ "${1-}" = --refresh-only ]; then exit 0; fi
systemctl --user enable sshd-hybrid.service 2>&1
systemctl --user restart sshd-hybrid.service
sleep 1
systemctl --user is-active sshd-hybrid.service
ss -Htln "sport = :$port"
for f in "$dir"/host_*.pub; do "$pre/bin/ssh-keygen" -lf "$f"; done
loginctl show-user "$(id -un)" -p Linger
