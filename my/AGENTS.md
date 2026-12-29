# Purpose of `my`

`my` gives developers short, consistent terminal commands for everyday tasks such as finding and resuming work, managing services, and cleaning up Git and Docker resources.

Keep `my` independent of these dotfiles. Require external tools only for the features that use them. Leave personal shortcuts and environment-specific policies to users.

Keep feature logic in Go. Limit `init.bash` to parent-shell operations. Pass actions and arguments as data without runtime `eval`.

## tmux sessions

Use one tmux session per Git worktree.
