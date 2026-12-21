# tmux Cheatsheet

Bindings from `.tmux.conf`. The prefix is `M-u`.

## Frequently Used

| Key       | Purpose                          |
| --------- | -------------------------------- |
| `M-u M-r` | Reload `~/.tmux.conf`            |
| `M-u h`   | Split pane side by side          |
| `M-u v`   | Split pane top and bottom        |
| `M-.`     | Select next pane                 |
| `M-,`     | Select previous pane             |
| `M-j`     | Toggle zoom for the current pane |
| `M-L`     | Switch to the next session       |
| `M-l`     | Switch to the last-used session  |

## Windows and Sessions

| Key               | Purpose                                                                |
| ----------------- | ---------------------------------------------------------------------- |
| `M-<` / `M->`     | Switch to the previous / next window                                   |
| `M-u s` / `M-u S` | Switch to the previous / next session (repeatable)                     |
| `M-u M-w`         | Choose a window                                                        |
| `M-u C-w`         | Rename the current window                                              |
| `M-u M-t`         | Open the tree chooser                                                  |
| `M-u M-s`         | Choose a session                                                       |
| `M-u C-s`         | Rename the current session                                             |
| `M-u M-K`         | Kill the current session                                               |
| `M-s`             | Pick a session in a popup, or create `main` if none exist (`tmux_new`) |
| `M-Up` / `M-Down` | Switch to the next / previous session                                  |
| `M-u M-d`         | Detach the client                                                      |

## Copy and Paste

| Key       | Purpose                          |
| --------- | -------------------------------- |
| `M-k`     | Enter copy-mode                  |
| `M-p`     | Paste the latest buffer          |
| `M-u M-p` | Choose a paste buffer            |
| `M-u Tab` | Search pane output with extrakto |

After `k get pods`, type `k logs `, press `M-u Tab`, and search for part of a Pod name.
Press `Tab` to paste the text into the active pane, `Enter` to copy it, or `Esc` to cancel.
The search includes other panes in the same window. Check pasted text before running it.

## Misc

| Key                                              | Purpose                            |
| ------------------------------------------------ | ---------------------------------- |
| `M-u Up` / `M-u Down` / `M-u Left` / `M-u Right` | Resize the current pane by 5 cells |
| `M-u u`                                          | Send `M-u` to the application      |
| `M-u r`                                          | Refresh the current client         |

## Function Keys

`F1`, `F2`, and `F3` open in the current pane's directory.

| Key                  | Purpose                                                     |
| -------------------- | ----------------------------------------------------------- |
| `F1`                 | Open a new window                                           |
| `F2`                 | Split top and bottom                                        |
| `F3`                 | Split side by side                                          |
| `F4`                 | Choose a session                                            |
| `F5`                 | Rotate panes in the current window                          |
| `F6`                 | Cycle to the next layout                                    |
| `F9` / `F10` / `F12` | Kill the current pane / window / session after confirmation |

## Discovery

| Command                  | Purpose                         |
| ------------------------ | ------------------------------- |
| `tmux list-keys \| less` | Inspect all active key bindings |
| `tmux show -g \| less`   | Inspect global options          |
