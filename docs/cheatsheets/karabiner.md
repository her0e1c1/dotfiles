# Karabiner Cheatsheet

These are the key remaps of the [Default profile](../../home/.config/karabiner/karabiner.json) on macOS.

## Every Keyboard

| Key                                        | Action                                |
| ------------------------------------------ | ------------------------------------- |
| Left Command alone                         | Eisu (英数); still Command when held  |
| Right Command alone                        | Kana (かな); still Command when held  |
| Right Command + H / J / K / L              | Left / Down / Up / Right arrow        |
| Fn + A / S / D / F / G / H / J / K / L / ; | 1 / 2 / 3 / 4 / 5 / 6 / 7 / 8 / 9 / 0 |
| Fn + Esc                                   | Forward Delete                        |
| Fn + 1..9 / 0 / - / =                      | F1..F9 / F10 / F11 / F12              |

## HHKB Only

The first complex rule applies these swaps only to keyboards with vendor ID 1278 (PFU, the maker of HHKB). Other keyboards keep their own Eisu, Kana, Space, Control, and Shift.

| Key          | Mapped to    |
| ------------ | ------------ |
| Eisu (英数)  | Fn           |
| Kana (かな)  | Left Control |
| Left Control | Space        |
| Left Shift   | Left Option  |
| Space        | Left Shift   |

On HHKB, the Fn rules above also work with Eisu, because this rule turns Eisu into Fn first.
