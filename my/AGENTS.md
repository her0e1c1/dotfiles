# Purpose of `my`

`my` finds developer work (repositories, branches, worktrees, PRs, sessions, containers, ports, files, history), then enters, shows or cleans it up.

Work in any repository, without these dotfiles. Require external tools only where used.

Aliases, shell keys and startup belong to the Bash profile; machine setup to `scripts/`; Google Cloud to `gcp/`.

Write logic in Go; `init.bash` only changes the parent shell. Pass actions and arguments as data, never `eval`.

Use one tmux session per Git worktree; only `internal/tmux` runs tmux or reads its environment.

## Consistency

Keep one meaning per name, flag and fzf key:

- `list` prints; `go` picks and enters.
- `rm` removes selected items; `clean`, items matching rules; `purge`, in bulk after confirmation, even unsaved work.
- `-h --help`; `-t --tmux` uses a tmux session; `-a --all` includes more; `-y --yes` skips confirmation.
- Enter: main action; Tab: multi-select; Ctrl-V: view (preview); Ctrl-O: open; Ctrl-Y: copy.
