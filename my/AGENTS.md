# Purpose of `my`

`my` finds what a developer is working on, then enters, shows or cleans it up: repositories, branches, worktrees, pull requests, tmux sessions, containers, ports, files, text and shell history.

Every command must work the same in any repository, on a machine without these dotfiles. Require external tools only for the features that use them.

Keep the rest with its caller:

- Aliases, keys and startup behavior: the Bash profile.
- Schedules, repository lists and machine setup: `scripts/`.
- Google Cloud targets and their kubectl contexts: `gcp/`.

Keep feature logic in Go. Limit `init.bash` to parent-shell operations. Pass actions and arguments as data without runtime `eval`.

## Removal

- `rm` removes items the user selects.
- `clean` removes items matching cleanup rules.
- `purge` removes items in bulk after confirmation, even unsaved work.

## tmux sessions

Use one tmux session per Git worktree. Run tmux and read its environment only in
`internal/tmux`.
