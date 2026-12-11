# macOS Home Server

Run these in Terminal on the server Mac while logged in with the account you will use remotely. The repository's `.env` must set `TARGET=macos-server`. `mise run system` uses `sudo` to change system settings and may also ask for your Mac login password to configure the screen lock.

```bash
mise run sync
```

`mise run sync` enables Stage Manager and applies the [common macOS settings](README.md). It also applies server-specific preferences:

- The bottom-left hot corner opens Mission Control without a modifier key.
- Antigravity and Claude are appended to the Dock if installed.
- The four-finger horizontal trackpad swipe to change Spaces is disabled.

```bash
mise run system
```

`mise run system` also opens the [iCloud restrictions profile](README.md#server-icloud-settings), which requires manual approval in System Settings.

- The Mac stays awake. The display turns off after 10 idle minutes, and the Mac asks for authentication as soon as the display turns off or the screen saver starts.
- Screen Sharing and SSH allow the account that ran the command and users already on each service's allowlist. If a service allowed all users, the script switches it to its allowlist.
- Macs that support automatic restart after power failure start up when power returns. FileVault may require a local unlock before remote services become available after a cold boot.

## Remote development

Connect to the server's hostname or IP address on your home network, or to its Tailscale address when both devices are on your tailnet. Use Screen Sharing for GUI apps and SSH for CLI tools, builds, and model jobs. `mise run install` installs mise, which loads each project's runtimes. `mise run sync` installs tmux through the shared mise tools, keeping sessions alive through SSH disconnects.

On the client, replace `USER` and `HOST` with your Mac account and server address. This example forwards a model API on the server's loopback port 11434 to the same loopback port on the client.

```bash
ssh -N -L 127.0.0.1:11434:127.0.0.1:11434 USER@HOST
```
