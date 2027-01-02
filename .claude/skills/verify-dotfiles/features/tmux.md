# tmux

The installed `.tmux.conf` replaces the prefix with `M-t` and adds pane, window
and session bindings.

## Sub-features

- `tmux.prefix`: `M-t` is the prefix.
- `tmux.shell`: panes open the account's login shell, which the installer sets to
  Bash, when tmux inherits a different `SHELL`.
- `tmux.panes`: `M-t h` and `M-t v` split in the current directory.
- `tmux.resize`: `M-t` and an arrow resize a pane by five cells. The arrow repeats
  without the prefix.
- `tmux.cycle`: `M-.` and `M-,` select the next and previous panes.
- `tmux.zoom`: `M-j` toggles zoom.
- `tmux.windows`: `F1` opens a window and `M->` and `M-<` move between windows.
- `tmux.reload`: `M-t M-r` reloads the configuration.
- `tmux.sessions`: `M-L` switches to the next session. `M-l` returns to the
  last-used session. `M-Up` and `M-Down` select the next and previous sessions.
- `tmux.named-session`: `t NAME` creates or selects the exact name.
- `tmux.copy`: `M-k` enters copy mode with vi keys, and `M-p` pastes.
- `tmux.choosers`: `M-t M-s` lists the sessions, and `M-t C-w` renames the window.
- `tmux.autosave`: while a client is attached, the status line saves every
  session to `~/.config/my/session.toml`, and `my t restore` reopens them.
- `tmux.confirm-kill`: F9, F10, and F12 prompt before closing a pane, window,
  or session. `M-t M-K` closes the session without a prompt.

## How to get to it (user POV)

- Run `tmux`, `t`, or `t NAME` at the Bash prompt.
- Press the bindings inside a session.

## Driving it with verify.sh

Preconditions: a run from `$v launch`, then `$v term "$RUN"`. The status bar
shows `:main]` and the date.

- **Prefix and split:** Leave the home directory first. The session starts
  there, so a pane would open there without the binding's directory. Type
  `clear; cd /tmp` and wait for `^/tmp$`. Then
  `$v shot "$RUN" before-split`, `$v keys "$RUN" M-t h`,
  `$v shot "$RUN" after-split`. The screen has two panes side by side. Confirm
  with
  `$v exec "$RUN" 'tmux list-panes -t main -F "#{pane_index} #{pane_width}x#{pane_height} #{pane_current_path}"'`,
  which lists two panes in `/tmp`.
  Press `M-t v` and check that the new pane is in `/tmp` too.
- **Resize and cycle:** With those three panes, press
  `$v keys "$RUN" M-t Up Up`. In the pane list, the heights of the two right
  panes change by 10. Read the active pane with
  `$v exec "$RUN" 'tmux display -p -t main "#{pane_index}"'`. `M-.` changes it,
  and `M-,` restores it.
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
- **Windows:** Press `F1` twice with `$v keys "$RUN" F1 F1`. Then
  `$v exec "$RUN" 'tmux list-windows -t main'` lists three windows, and the
  third is active. With two windows, both keys would land on the other one, so
  the direction would not show. Press `$v keys "$RUN" 'M-<'` twice, then
  `$v keys "$RUN" 'M->'` once. Quote the keys, because Bash reads a bare `<`
  or `>` as a redirection. After each key, run
  `$v exec "$RUN" 'tmux display-message -p -t main "#{window_index}"'`. Expect
  `2`, `1` and `2`.
- **Reload:** Change an option at runtime with
  `$v exec "$RUN" 'tmux set -g status-right VERIFY-STALE'` and wait for
  `VERIFY-STALE`. Press `$v keys "$RUN" M-t M-r`, then
  `$v wait "$RUN" 'Reloaded!' 3`. Run
  `$v exec "$RUN" 'tmux show-options -gv status-right'` and expect the
  configured date format, not `VERIFY-STALE`.
- **Switch sessions.** Create two sessions with
  `$v exec "$RUN" 'tmux new-session -d -s other && tmux new-session -d -s third'`
  so the next session and the last-used one differ. From `main`, press `M-L`
  twice. After each press, run
  `$v exec "$RUN" 'tmux list-clients -F "#{session_name}"'` and expect
  `other`, then `third`. Press `M-l` and expect `other`, the last-used
  session, not `main`, the next one.
- **Switch with arrow keys.** From `other`, press `M-Up` and wait for
  `:third\]`. Press `M-Down` and wait for `:other\]`. Press `M-Down` again
  and confirm `main` with `tmux list-clients`.
- **Copy and paste:** Type `clear; printf 'copy-%s\n' me` and wait for
  `^copy-me$`. Press `$v keys "$RUN" M-k H 0 Space '$' Enter`.
  `$v exec "$RUN" 'tmux show-buffer'` prints `copy-me`. Press `M-p` and wait for
  `\$ copy-me` at the prompt. Press Ctrl-u.
- **Choosers:** Press `$v keys "$RUN" M-t M-s`.
  `$v exec "$RUN" 'tmux display -p -t main "#{pane_mode}"'` prints `tree-mode`.
  Press `q`, then `$v keys "$RUN" M-t C-w w i n x Enter`. Confirm that
  `$v exec "$RUN" 'tmux display -p -t main "#{window_name}"'` prints `winx`.
  The status bar keeps showing the active pane's directory name.
- **Named session:** Create a detached `verify-dev-api` session with
  `$v exec "$RUN" 'tmux new-session -d -s verify-dev-api'`. Type
  `t verify-dev` and wait for `:verify-dev\]`. Use `tmux list-sessions` and
  `tmux list-clients` through `$v exec` to confirm both names exist and the
  client is on `verify-dev`. Switch back with `M-l` and wait for `:main\]`.
  Repeat `t verify-dev` and confirm the same session is selected.
- **Confirm closing:** In the new `verify-dev` session, press
  `M-t h` to create a second pane. Press F9 and wait for
  `Kill pane[?]`. Press `n` and confirm both remain with `tmux list-panes -t verify-dev`.
  Press F9 again,
  wait for the prompt, and press `y`. Confirm that one pane remains. Press
  F10 and wait for `Kill window[?]`, then F12 and wait for `Kill session[?]`.
  Answer each with `n`, and confirm with `tmux list-windows -t verify-dev` and
  `tmux list-sessions` that both remain.
- **Autosave:** Create a detached session with
  `$v exec "$RUN" 'tmux new-session -d -s verify-save -c /tmp'`. Wait a few
  seconds, then `$v exec "$RUN" 'cat ~/.config/my/session.toml'` has a
  `[verify-save]` table with `/tmp` in `panes`. Close it with
  `tmux kill-session -t verify-save` through `$v exec`, run `my t restore` in the
  terminal and confirm with `tmux list-sessions` that it is back.
- **Close without a prompt:** From `verify-dev`, press `$v keys "$RUN" M-t M-K`.
  `tmux list-sessions` no longer lists `verify-dev`. This also ends the
  terminal, so follow the last gotcha.

## Gotchas

- `$v exec "$RUN" 'tmux ...'` talks to the same server as the screen. Use it to
  observe, not to perform the action under test.
- `M-s` and `M-S` go to the active pane. `M-t M-s` opens the session list.
- `t` typed outside tmux attaches instead of switching. `term` always starts
  inside tmux, so report that path as unverified.
- `F9`, `F10` and `F12` require confirmation before killing. Killing the
  session that the terminal shows ends the terminal, even when other sessions
  remain. Once it closes, run `$v doctor "$RUN"`. If the check passes, run
  `$v term "$RUN"`. It opens a new terminal on `main`, and starts `main` if
  that session is gone too.
