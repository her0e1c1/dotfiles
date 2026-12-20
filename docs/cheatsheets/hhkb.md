# HHKB Cheatsheet

HHKB stores up to four Bluetooth pairings, in slots 1 to 4.

## Pair New Device

1. Press `Fn + Q` to enter pairing standby mode.
2. Press one of `Fn + Ctrl + 1..4` to choose the slot.
3. On the device, open Bluetooth settings and select HHKB.

## Switch Device

- `Fn + Ctrl + 1..4` switches to a slot.
- `Fn + Ctrl + 0` switches back to USB.

## Remove Pairings

Press `Fn + Q` to enter pairing standby mode, then press one of these:

- `Fn + Ctrl + BS + 1..4` deletes the pairing in that slot.
- `Fn + Z + BS` deletes all pairings.

## Cancel Pairing Mode

Press `Fn + X` in pairing standby mode.

## Restore the Hardware Keymap

The saved keymaps are for these Japanese-layout models. Do not load them on another model or layout.

1. Download the [HHKB Keymap Tool](https://happyhackingkb.com/jp/download/) for your keyboard.
2. Connect the keyboard over USB.
3. Load the saved keymap in the tool.

| Keyboard                                | Tool                          | Saved keymap                                   |
| --------------------------------------- | ----------------------------- | ---------------------------------------------- |
| Professional HYBRID Type-S (PD-KB820BS) | HHKB Professional Keymap Tool | [hhkb.hks](../../config/keyboard/hhkb.hks)     |
| Studio (PD-ID120B)                      | HHKB Studio Keymap Tool       | [studio.hks](../../config/keyboard/studio.hks) |

## Karabiner-Elements (macOS)

These remaps assume the saved HHKB keymaps above, which send Eisu and Kana. The first complex rule of the [Default profile](../../home/.config/karabiner/karabiner.json) applies them only to keyboards with vendor ID 1278 (PFU, the maker of HHKB), so the built-in keyboard and other keyboards keep their own Eisu, Kana, Space, Control, and Shift.

| Key          | Mapped to    |
| ------------ | ------------ |
| Eisu (英数)  | Fn           |
| Kana (かな)  | Left Control |
| Left Control | Space        |
| Left Shift   | Left Option  |
| Space        | Left Shift   |

The later complex rules apply to every keyboard and see the remapped keys:

| Key                                        | Action                                |
| ------------------------------------------ | ------------------------------------- |
| Left Command alone                         | Eisu (英数); still Command when held  |
| Right Command alone                        | Kana (かな); still Command when held  |
| Right Command + H / J / K / L              | Left / Down / Up / Right arrow        |
| Fn + A / S / D / F / G / H / J / K / L / ; | 1 / 2 / 3 / 4 / 5 / 6 / 7 / 8 / 9 / 0 |
| Fn + Esc                                   | Forward Delete                        |
| Fn + 1..9 / 0 / - / =                      | F1..F9 / F10 / F11 / F12              |
