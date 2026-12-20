# macOS Home Server

Log in to the server Mac with the account you will use remotely, and set `TARGET=macos-server` in `~/dotfiles/.env`. Then run both commands from the dotfiles repository in Terminal.

```bash
mise run sync
```

`mise run sync` applies the [common macOS settings](README.md) and these server preferences:

- The bottom-left hot corner opens Mission Control.
- Antigravity and Claude are appended to the Dock if installed.

```bash
mise run system
```

`mise run system` uses `sudo` and may also ask for your Mac login password to set the screen lock. It applies these settings:

- The Mac stays awake. The display turns off after 10 idle minutes, and the Mac asks for authentication as soon as the display turns off or the screen saver starts.
- Screen Sharing and SSH allow the account that ran the command and users already on each service's allowlist. If a service allowed all users, the script switches it to its allowlist.
- The Mac starts up when power returns, if its hardware supports it. After a cold boot, FileVault may require a local unlock before remote services are available.

It also opens the [iCloud restrictions profile](README.md#server-icloud-settings), which you must approve in System Settings.

## Remote development

Connect to the server's hostname or IP address on your home network, or to its Tailscale address when both devices are on your tailnet. Use Screen Sharing for GUI apps and SSH for CLI tools, builds, and model jobs. Run long jobs in tmux so they survive SSH disconnects.

To reach a model API on the server's loopback port 11434, forward it to the same port on the client. Replace `USER` and `HOST` with your Mac account and server address.

```bash
ssh -N -L 127.0.0.1:11434:127.0.0.1:11434 USER@HOST
```
