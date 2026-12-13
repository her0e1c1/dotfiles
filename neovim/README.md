# Neovim

Build the image from the repository root, then run `n [args...]` in any
directory to open its files. `n` runs the `bin/nvim` launcher, which the sync
links to `~/.local/bin/nvim` when `NEOVIM_IMAGE=on` is in `.env`. The launcher
mounts only the current directory, so open files below it.

```bash
mise run nvim:build
```

Add `--no-cache` to rebuild every layer.

See the [Neovim cheatsheet](../docs/cheatsheets/nvim.md) and the [cheatsheet index](../docs/cheatsheets/README.md).
