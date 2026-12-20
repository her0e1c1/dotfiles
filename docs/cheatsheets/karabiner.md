# Karabiner Cheatsheet

The [Default profile](../../home/.config/karabiner/karabiner.json) applies to every keyboard. It remaps these keys first:

| Key          | Mapped to    |
| ------------ | ------------ |
| Eisu (英数)  | Fn           |
| Kana (かな)  | Left Control |
| Left Control | Space        |
| Left Shift   | Left Option  |
| Space        | Left Shift   |

The complex rules then act on the remapped keys:

| Key                                        | Action                                |
| ------------------------------------------ | ------------------------------------- |
| Left Command alone                         | Eisu (英数); still Command when held  |
| Right Command alone                        | Kana (かな); still Command when held  |
| Right Command + H / J / K / L              | Left / Down / Up / Right arrow        |
| Fn + A / S / D / F / G / H / J / K / L / ; | 1 / 2 / 3 / 4 / 5 / 6 / 7 / 8 / 9 / 0 |
| Fn + Esc                                   | Forward Delete                        |
| Fn + 1..9 / 0 / - / =                      | F1..F9 / F10 / F11 / F12              |
