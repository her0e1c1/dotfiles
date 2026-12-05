# macOS Setup

Run from the dotfiles repository as the Mac user whose settings you want to change.

```bash
mise run sync
```

`scripts/bootstrap.sh` applies the same settings during the first setup. If the changes do not take effect immediately, log out and back in.

To set the hostname, add `LOCAL_HOSTNAME` to the repository's `.env` and
run `mise run system`. The curl installer uses `~/dotfiles/.env`.

```dotenv
LOCAL_HOSTNAME=mini.local
```

Setup uses this value for both the macOS system hostname and the local Bonjour
address. An unset or empty value keeps the existing hostname.

| Setting                                | Value                                                                                    |
| -------------------------------------- | ---------------------------------------------------------------------------------------- |
| Appearance                             | Dark                                                                                     |
| Dock auto-hide                         | Enabled                                                                                  |
| Dock icon size                         | 128                                                                                      |
| Stage Manager                          | Enabled                                                                                  |
| Finder view style                      | List                                                                                     |
| App Exposé trackpad gesture            | Swipe down with four fingers                                                             |
| Press-and-hold accent menu             | Disabled                                                                                 |
| Trackpad tap to click                  | Enabled                                                                                  |
| Trackpad dragging style                | Three-finger drag                                                                        |
| Trackpad tap to drag                   | Disabled                                                                                 |
| Trackpad three-finger horizontal swipe | Disabled                                                                                 |
| Trackpad three-finger vertical swipe   | Disabled                                                                                 |
| Mouse tracking speed                   | 2.5                                                                                      |
| Trackpad tracking speed                | 2.5                                                                                      |
| Dock pinned apps                       | Finder → Safari → Terminal → ChatGPT (if installed in `/Applications`) → System Settings |

Dock setup replaces the current list of pinned apps each time it runs. Finder is displayed automatically by macOS.

## Claude app settings

`sync` does not apply this setting, so set it by hand in the Claude desktop app under **Settings → Code** (**Claude Code** in some versions).

| Setting                   | Value  |
| ------------------------- | ------ |
| Archive inactive sessions | 7 days |

Archiving a session also cleans up its worktree, which keeps old worktrees from filling the disk. A worktree with uncommitted changes stays only for a while, and files that Git does not track, such as `.env`, can be deleted.

## Server iCloud settings

From a graphical session on the server Mac, run the following command to apply the [home server settings](server.md) and open the configuration profile. The repository's `.env` must set `TARGET=macos-server`.

```bash
mise run system
```

In **System Settings → General → Device Management**, select **macOS Server iCloud Restrictions** under **Downloaded** and click **Install**. Use a screen sharing session if the server has no display. [Apple’s profile installation guide](https://support.apple.com/guide/mac-help/mh35561/mac)

The profile disables iCloud Drive (including Desktop and Documents), Photos, Keychain, Notes, Contacts, Calendar, Safari bookmark sync, and iCloud Mail for all users on the Mac. If the Mac already syncs files or photos, [copy anything you need locally](https://support.apple.com/en-us/108306) before installing the profile.

You can run `mise run system` again to open an updated profile for installation. To remove the restrictions, remove the profile in **Device Management**.
