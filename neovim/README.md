# Neovim

Build the image from the repository root, then run `n [args...]` in any
directory to open its files.

```bash
mise run nvim:build
```

Add `--no-cache` to rebuild every layer.

`n` mounts [`nvim/`](nvim) as `~/.config/nvim`, so edits saved inside the
container stay in the repository. LazyVim records its first run and the
`:LazyExtras` choices in `nvim/lazyvim.json`, which Git ignores.

See the [Neovim cheatsheet](../docs/cheatsheets/nvim.md) and the [cheatsheet index](../docs/cheatsheets/README.md).
