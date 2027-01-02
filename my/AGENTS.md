# Purpose of `my`

`my` finds developer work (repositories, branches, worktrees, PRs, sessions, containers, ports, files, history), then enters, shows or cleans it up.

Work in any repository, without these dotfiles. Require external tools only where used.

Bash profile owns aliases, keys and startup; `scripts/` machine setup; `gcp/` Google Cloud.

Write logic in Go; `init.bash` only changes the parent shell. Pass data as arguments, never `eval`.

One tmux session per worktree; only `navigation/tmux` runs tmux or reads its env.

## CLI

One meaning per name, flag and key:

- `list` prints to stdout, tables via `internal/list`; with `-p --pick`, only rows picked in fzf.
- `go` picks and enters.
- `rm` removes selected items; `clean`, items matching rules; `purge`, in bulk after confirmation, even unsaved work.
- `-a --all` includes everything; `-t --tmux` uses tmux; `-y --yes` skips confirmation.
- Enter: main action; Tab: multi-select; Ctrl-V: preview; Ctrl-O: open; Ctrl-Y: copy.
