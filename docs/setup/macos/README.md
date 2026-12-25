# macOS Setup

Run this from the dotfiles repository, as the Mac user whose settings you want to change:

```bash
mise run sync
```

`scripts/bootstrap.sh` applies the same settings during the first setup. If a change does not take effect, log out and back in.

To set the hostname and the Bonjour name, add a line such as `LOCAL_HOSTNAME=mini.local` to `~/dotfiles/.env` and run `mise run system`. An empty value keeps the current hostname. An invalid value stops every setup phase before it changes anything.

| Setting                                | Value                                                                                    |
| -------------------------------------- | ---------------------------------------------------------------------------------------- |
| Appearance                             | Dark                                                                                     |
| Dock auto-hide                         | Enabled                                                                                  |
| Dock icon size                         | 128                                                                                      |
| Automatically rearrange Spaces         | Disabled                                                                                 |
| Stage Manager                          | Enabled                                                                                  |
| Finder view style                      | List                                                                                     |
| App Exposé trackpad gesture            | Swipe down with four fingers                                                             |
| Press-and-hold accent menu             | Disabled                                                                                 |
| Trackpad tap to click                  | Enabled                                                                                  |
| Trackpad dragging style                | Three-finger drag                                                                        |
| Trackpad three-finger horizontal swipe | Disabled                                                                                 |
| Trackpad three-finger vertical swipe   | Disabled                                                                                 |
| Mouse tracking speed                   | 2.5                                                                                      |
| Trackpad tracking speed                | 2.5                                                                                      |
| Dock pinned apps                       | Finder → Safari → Terminal → ChatGPT (if installed in `/Applications`) → System Settings |

Each run resets the pinned Dock apps to this list.

## Server iCloud settings

Set `TARGET=macos-server` in `~/dotfiles/.env` on the server Mac. In a graphical session, run this to apply the [home server settings](server.md) and open the configuration profile:

```bash
mise run system
```

The profile disables iCloud Drive (including Desktop and Documents), Photos, Keychain, Notes, Contacts, Calendar, Reminders, Freeform, Safari bookmark sync, and iCloud Mail for all users on the Mac. If the Mac already syncs files or photos, [copy anything you need locally](https://support.apple.com/en-us/108306) before you install the profile.

In **System Settings → General → Device Management**, select **macOS Server iCloud Restrictions** under **Downloaded** and click **Install**. Use Screen Sharing if the server has no display. See [Apple's profile installation guide](https://support.apple.com/guide/mac-help/mh35561/mac).

To open an updated profile, run `mise run system` again. To lift the restrictions, remove the profile in **Device Management**.
