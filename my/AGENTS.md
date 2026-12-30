# Purpose of `my`

`my` gives developers short, consistent terminal commands for everyday tasks such as finding and resuming work, managing services, and cleaning up Git and Docker resources.

Keep `my` independent of these dotfiles. Require external tools only for the features that use them. Leave personal shortcuts and environment-specific policies to users.

Keep feature logic in Go. Limit `init.bash` to parent-shell operations. Only evaluate scripts returned on fd 3 by a successful `my --shell`. Generate them in `internal/shell` and quote every dynamic value with `Quote`.

## tmux sessions

Use one tmux session per Git worktree.
