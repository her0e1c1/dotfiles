# tmux

The installed `.tmux.conf` replaces the prefix with `M-u` and adds pane, window
and session bindings.

## Sub-features

- `tmux.prefix`: `M-u` is the prefix.
- `tmux.panes`: `M-u h` and `M-u v` split in the current directory.
- `tmux.zoom`: `M-j` toggles zoom.
- `tmux.windows`: `F1` opens a window and `M->` and `M-<` move between windows.
- `tmux.reload`: `M-u M-r` reloads the configuration.
- `tmux.popup`: `M-s` opens the session picker popup.

## How to get to it (user POV)

- Run `tmux`, or `t` at the Bash prompt.
- Press the bindings inside a session.

## Driving it with verify.sh

Preconditions: a run from `$v launch`, then `$v term "$RUN"`. The status bar
shows `:main]` and the date.

- **Prefix and split:** `$v shot "$RUN" before-split`, `$v keys "$RUN" M-u h`,
  `$v shot "$RUN" after-split`. The screen has two panes side by side. Confirm
  with
  `$v exec "$RUN" 'tmux list-panes -t main -F "#{pane_index} #{pane_width}x#{pane_height} #{pane_current_path}"'`,
  which lists two panes with the same path.
- **Zoom:** `$v keys "$RUN" M-j`, then
  `$v exec "$RUN" 'tmux display -p -t main "#{window_zoomed_flag}"'` prints `1`.
  Press `M-j` again and it prints `0`.
- **Windows:** `$v keys "$RUN" F1`, then
  `$v exec "$RUN" 'tmux list-windows -t main'` lists two windows.
- **Reload:** `$v keys "$RUN" M-u M-r`, then `$v wait "$RUN" 'Reloaded!' 3`.
- **Popup:** with only `main` present, `$v keys "$RUN" M-s` opens a popup that
  selects the single session and closes. Create a second one with
  `$v exec "$RUN" 'tmux new-session -d -s other'`, press `M-s` again, and
  `$v wait "$RUN" 'tmux >'`. Close it with `$v keys "$RUN" Escape`.

## Gotchas

- `$v exec "$RUN" 'tmux ...'` talks to the same server as the screen. Use it to
  observe, not to perform the action under test.
- `M-s` alone opens the popup. `M-u M-s` opens `choose-session`.
- `M-.` and `M-,` cycle panes. `M-L` switches sessions, although the cheatsheet
  says it jumps to the previous window.
- `F9`, `F10` and `F12` kill without confirmation. Killing the last session ends
  the terminal, and `term` needs a new run.
