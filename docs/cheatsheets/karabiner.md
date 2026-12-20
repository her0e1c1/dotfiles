# Karabiner Cheatsheet

The [Default profile](../../home/.config/karabiner/karabiner.json) remaps these keys only on HHKB keyboards, matched by the PFU vendor ID `1278` in a `device_if` condition. The saved HHKB keymaps in [config/keyboard](../../config/keyboard/README.md) send Eisu and Kana, and this swap turns those keys into Fn and Control. The built-in keyboard and other keyboards keep Space and Control as printed.

| Key          | Mapped to    |
| ------------ | ------------ |
| Eisu (英数)  | Fn           |
| Kana (かな)  | Left Control |
| Left Control | Space        |
| Left Shift   | Left Option  |
| Space        | Left Shift   |

On every keyboard, the later rules act on the keys after this remap:

| Key                                        | Action                                |
| ------------------------------------------ | ------------------------------------- |
| Left Command alone                         | Eisu (英数); still Command when held  |
| Right Command alone                        | Kana (かな); still Command when held  |
| Right Command + H / J / K / L              | Left / Down / Up / Right arrow        |
| Fn + A / S / D / F / G / H / J / K / L / ; | 1 / 2 / 3 / 4 / 5 / 6 / 7 / 8 / 9 / 0 |
| Fn + Esc                                   | Forward Delete                        |
| Fn + 1..9 / 0 / - / =                      | F1..F9 / F10 / F11 / F12              |
