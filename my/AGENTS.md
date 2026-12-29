# Purpose of `my`

`my` gives developers short, consistent terminal commands for everyday tasks such as finding and resuming work, managing services, and cleaning up Git and Docker resources.

Keep `my` independent of these dotfiles. Require external tools only for the features that use them. Leave personal shortcuts and environment-specific policies to users.

## tmux sessions

Use one tmux session per Git worktree. Identify the session by the absolute path to the worktree root so `my tmux start .` reuses it from any subdirectory, even after a branch switch.
