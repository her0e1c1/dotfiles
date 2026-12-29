# Purpose of `my`

`my` gives developers short, consistent terminal commands for everyday tasks such as finding and resuming work, managing services, and cleaning up Git and Docker resources.

Keep `my` independent of these dotfiles. Require external tools only for the features that use them. Leave personal shortcuts and environment-specific policies to users.

`my init bash` binds only Ctrl-R (history) and Alt-m u (insert URLs). Add no other default keys or aliases. Users set the rest, and override these two, in their own shell configuration after the init line.

## tmux sessions

Use one tmux session per Git worktree.
