# sshd-hybrid

A second SSH server for a Linux host with Homebrew: Homebrew's OpenSSH on port
7122, run as the login user through systemd, public keys only. It accepts the
hybrid post-quantum key type that the distribution's own OpenSSH does not know.

Install or update, on the host (safe to run again; open sessions survive):

```sh
./install-sshd-hybrid.sh                  # also restarts the server
./install-sshd-hybrid.sh --refresh-only   # leaves the running server alone
```

Then add public keys to `~/.sshd-hybrid/authorized_keys` and open the port in
the firewall.

## After a Homebrew upgrade

A running sshd starts a helper from its own versioned folder for every new
connection. Upgrading OpenSSH deletes that folder, and every new login fails
with `kex_exchange_identification: read: Connection reset by peer`, while open
connections keep working.

`sshd-hybrid-refresh` repairs this: it restarts the server when the installed
OpenSSH is no longer the running one, or when new connections get no answer.
It runs when Homebrew's packages change (`sshd-hybrid-refresh.path`) and hourly
(`sshd-hybrid-refresh.timer`). It does not restart into a version that rejects
the configuration.

```sh
journalctl --user -u sshd-hybrid-refresh   # what it did
systemctl --user start sshd-hybrid-refresh # check now
```
