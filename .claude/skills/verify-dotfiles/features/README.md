# Dotfiles verification map

Each feature file is the recipe for one feature. Start each recipe from a new
run that you launched, unless its preconditions say otherwise, and require
every `$v doctor "$RUN"` line to start with `ok:`. Run each command as written.

## Features

- [Install and sync](./installer.md) covers target selection, linking, resync,
  the login shell and installer errors.
- [Bash profile](./shell.md) covers startup, aliases, directory jumps, history
  search, file pickers, direnv approval, and the update notice.
- [tmux](./tmux.md) covers the prefix, Bash pane startup, panes, windows,
  sessions, and reload.
- [Tig](./tig.md) covers file editing, blame, directory selection, and commit ID copying.
- [Containerized Neovim](./neovim.md) covers the `nvim` launcher, the mounted
  Lua modules, the plugin lock, the Glow Markdown preview, and the picker
  ignore rules.

## Skips

- Report an unreachable path with the attempted command and the unmet
  precondition.
- Do not report a skipped entry point as verified through a different path.

## Feature file format

Each feature file starts with an H1 title and one paragraph on the
user-visible behavior, then exactly four H2 sections in this order:
`Sub-features`, `How to get to it (user POV)`, `Driving it with verify.sh`, and
`Gotchas`.
