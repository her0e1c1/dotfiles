# tmux

The installed `.tmux.conf` replaces the prefix with `M-u` and adds pane, window
and session bindings.

## Sub-features

- `tmux.prefix`: `M-u` is the prefix.
- `tmux.shell`: panes open Bash when tmux inherits a different `SHELL`.
- `tmux.panes`: `M-u h` and `M-u v` split in the current directory.
- `tmux.zoom`: `M-j` toggles zoom.
- `tmux.windows`: `F1` opens a window and `M->` and `M-<` move between windows.
- `tmux.reload`: `M-u M-r` reloads the configuration.
- `tmux.popup`: `M-s` opens the session picker popup.
- `tmux.sessions`: `M-L` switches to the next session. `M-l` returns to the
  last-used session. `M-Up` and `M-Down` select the next and previous sessions.
- `tmux.named-session`: `t NAME` creates or selects the exact name.
- `tmux.confirm-kill`: F9, F10, and F12 prompt before closing a pane, window,
  or session.

## How to get to it (user POV)

- Run `tmux`, `t`, or `t NAME` at the Bash prompt.
- Press the bindings inside a session.

## Driving it with verify.sh

Preconditions: a run from `$v launch`, then `$v term "$RUN"`. The status bar
shows `:main]` and the date.

- **Prefix and split:** `$v shot "$RUN" before-split`, `$v keys "$RUN" M-u h`,
  `$v shot "$RUN" after-split`. The screen has two panes side by side. Confirm
  with
  `$v exec "$RUN" 'tmux list-panes -t main -F "#{pane_index} #{pane_width}x#{pane_height} #{pane_current_path}"'`,
  which lists two panes with the same path.
  Press `M-u v` and check that the new pane keeps the active pane's directory.
- **Shell:** Start a separate server in the Ubuntu run with `SHELL=/bin/sh`.

  ```sh
  $v exec "$RUN" 'env -u TMUX SHELL=/bin/sh tmux -L verify-shell new-session -d -s shell-check &&
    tmux -L verify-shell show-options -gv default-shell &&
    tmux -L verify-shell list-panes -t shell-check -F "#{pane_current_command}"'
  ```

  Expect `/bin/bash` and `bash`. Stop the separate server with
  `$v exec "$RUN" 'tmux -L verify-shell kill-server'`.
  The Ubuntu run covers the `/bin/bash` path. Report Homebrew Bash as unverified.
- **Zoom:** `$v keys "$RUN" M-j`, then
  `$v exec "$RUN" 'tmux display -p -t main "#{window_zoomed_flag}"'` prints `1`.
  Press `M-j` again and it prints `0`.
- **Windows:** `$v keys "$RUN" F1`, then
  `$v exec "$RUN" 'tmux list-windows -t main'` lists two windows. Press `M-<` and `M->`.
  Use `$v exec "$RUN" 'tmux display-message -p -t main "#{window_index}"'` after
  each key to confirm that the active window changes.
- **Reload:** `$v keys "$RUN" M-u M-r`, then `$v wait "$RUN" 'Reloaded!' 3`.
- **Popup:** with only `main` present, `$v keys "$RUN" M-s` opens a popup that
  selects the single session and closes. Create a second one with
  `$v exec "$RUN" 'tmux new-session -d -s other'`, press `M-s` again, and
  `$v wait "$RUN" 'tmux >'`. Close it with `$v keys "$RUN" Escape`.
- **Switch sessions.** With both sessions present, press `M-L`. Run
  `$v exec "$RUN" 'tmux list-clients -F "#{session_name}"'` and expect `other`.
  Press `M-l` and run the same check. Expect `main`.
- **Switch with arrow keys.** Create a third session with
  `$v exec "$RUN" 'tmux new-session -d -s third'`. From `main`, press `M-Up`
  and wait for `:other\]`. Press `M-Down` and wait for `:main\]`.
  Confirm both switches with `tmux list-clients`.
- **Select from the popup.** Back in `main`, press `M-s` and wait for `tmux >`.
  Run `$v keys "$RUN" o t h e r Enter`. Wait for `:other\]` and confirm
  `other` with `tmux list-clients`.
- **Named session:** Create a detached `verify-dev-api` session with
  `$v exec "$RUN" 'tmux new-session -d -s verify-dev-api'`. Type
  `t verify-dev` and wait for `:verify-dev\]`. Use `tmux list-sessions` and
  `tmux list-clients` through `$v exec` to confirm both names exist and the
  client is on `verify-dev`. Switch back with `M-l`, repeat `t verify-dev`,
  and confirm the same session is selected.
- **Confirm closing a pane:** In the new `verify-dev` session, press
  `M-u h` to create a second pane. Press F9 and wait for
  `Kill pane[?]`. Press `n` and confirm both remain with `tmux list-panes -t verify-dev`.
  Press F9 again,
  wait for the prompt, and press `y`. Confirm that one pane remains.

## Gotchas

- `$v exec "$RUN" 'tmux ...'` talks to the same server as the screen. Use it to
  observe, not to perform the action under test.
- `M-s` alone opens the popup. `M-u M-s` opens `choose-session`.
- `M-.` and `M-,` cycle panes.
- `F9`, `F10` and `F12` require confirmation before killing. Killing the last session ends
  the terminal. Once it closes, run `$v doctor "$RUN"`. If the check passes,
  run `$v term "$RUN"` to open a new terminal in the same run.
