# Dotfiles verification map

This directory is the maintained source for verifying the user-facing behavior
of this repository. Read the index before driving, then use the matching feature
file as the recipe.

## Baseline preconditions

- Set `v=.claude/skills/verify-dotfiles/scripts/verify.sh`.
- Launch with `$v launch` and keep the printed `RUN` id.
- Run `$v doctor "$RUN"` and require every line to start with `ok:`.
- Drive only a run that you launched.

## Driving conventions

- Start every recipe from a new run unless its preconditions say otherwise.
- Use `exec` for commands whose output and exit status are the proof.
- Use `term`, `type`, `keys`, `wait` and `shot` for anything a user does at a
  prompt or with a key.
- Treat every command as literal.
- End with `$v cleanup "$RUN"`. Do not remove evidence.

## Proof and skip reporting

- Capture the user action and the resulting state, not only the final screen.
- Record the feature ID and entry point used with every artifact.
- Report an unreachable path with the attempted command and the unmet
  precondition.
- Do not report a skipped entry point as verified through a different path.

## Feature entry contract

Each feature file starts with an H1 title and one paragraph describing the
user-visible behavior. It then uses exactly four H2 sections in this order:
`Sub-features`, `How to get to it (user POV)`,
`Driving it with verify.sh`, and `Gotchas`.

## Features

- [Install and sync](./installer.md) covers target selection, linking, resync,
  the login shell and installer errors.
- [Bash profile](./shell.md) covers startup, aliases, directory jumps, file
  pickers, and the update notice.
- [tmux](./tmux.md) covers the prefix, Bash pane startup, panes, windows,
  sessions, and reload.
- [Containerized Neovim](./neovim.md) covers `nvim_start` and the mounted Lua
  modules.
