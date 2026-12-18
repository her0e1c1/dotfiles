# tmux Cheatsheet

Bindings from this repo's `.tmux.conf`.

## Frequently Used

| Key       | Purpose                          |
| --------- | -------------------------------- |
| `M-u`     | tmux prefix in this config       |
| `M-u M-r` | Reload `~/.tmux.conf`            |
| `M-u h`   | Split pane side by side          |
| `M-u v`   | Split pane top and bottom        |
| `M-.`     | Select next pane                 |
| `M-,`     | Select previous pane             |
| `M-j`     | Toggle zoom for the current pane |
| `M-L`     | Switch to the next session       |
| `M-l`     | Switch to the last-used session  |

## Windows and Sessions

| Key               | Purpose                                                                   |
| ----------------- | ------------------------------------------------------------------------- |
| `M-<` / `M->`     | Switch to the previous / next window                                      |
| `M-u s` / `M-u S` | Switch to the previous / next session (repeatable)                        |
| `M-u M-w`         | Choose a window                                                           |
| `M-u C-w`         | Rename the current window                                                 |
| `M-u M-t`         | Open the tree chooser                                                     |
| `M-u M-s`         | Choose a session                                                          |
| `M-u C-s`         | Rename the current session                                                |
| `M-u M-K`         | Kill the current session                                                  |
| `M-s`             | Open `tmux_new` in a popup for fuzzy session switching or creating `main` |
| `M-Up` / `M-Down` | Switch to the next / previous session                                     |
| `M-u M-d`         | Detach the client                                                         |

## Panes

| Key                                              | Purpose                            |
| ------------------------------------------------ | ---------------------------------- |
| `M-u Up` / `M-u Down` / `M-u Left` / `M-u Right` | Resize the current pane by 5 cells |

## Copy and Paste

| Key       | Purpose                 |
| --------- | ----------------------- |
| `M-k`     | Enter copy-mode         |
| `M-p`     | Paste the latest buffer |
| `M-u M-p` | Choose a paste buffer   |

## Misc

| Key     | Purpose                                |
| ------- | -------------------------------------- |
| `M-u u` | Send the prefix key to the application |
| `M-u r` | Refresh the current client             |

## Function Keys

| Key   | Purpose                                       |
| ----- | --------------------------------------------- |
| `F1`  | New window in the current pane path           |
| `F2`  | Split top and bottom in the current pane path |
| `F3`  | Split side by side in the current pane path   |
| `F4`  | Choose a session                              |
| `F5`  | Rotate panes in the current window            |
| `F6`  | Cycle to the next layout                      |
| `F9`  | Kill the current pane after confirmation      |
| `F10` | Kill the current window after confirmation    |
| `F12` | Kill the current session after confirmation   |

## Discovery

| Command                         | Purpose                         |
| ------------------------------- | ------------------------------- |
| `tmux list-keys \| less`        | Inspect all active key bindings |
| `tmux show -g \| less`          | Inspect global options          |
| `tmux source-file ~/.tmux.conf` | Reload config manually          |
