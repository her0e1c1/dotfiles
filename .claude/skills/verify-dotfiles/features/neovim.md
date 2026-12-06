# Containerized Neovim

`n` runs `nvim_start`, which starts Neovim in the `nvim:stable` image with the
current directory and every module under `neovim/lua` mounted.

## Sub-features

- `nvim.modules`: every Lua module in the repository loads.
- `nvim.cwd`: Neovim sees the files in the current directory.
- `nvim.lock`: every installed plugin is at its `lazy-lock.json` commit.

## How to get to it (user POV)

- Type `n [args...]` or `nvim_start [args...]` at the Bash prompt.
- Build the image with `mise run nvim:build` from the repository root.

## Driving it with verify.sh

Preconditions: a run from `$v launch`. `nvim` runs on the host's Docker, not
inside the run's container. The first call builds a run-scoped image, which
downloads Neovim and its plugins.

- **Modules:** `$v nvim "$RUN" --headless -l neovim/check-modules.lua` exits 0
  with no `FAIL` line.
- **Plugin lock:** `$v nvim "$RUN" --headless -l neovim/check-lock.lua` exits 0
  with no `FAIL` line.
- **Checkout visibility:** the helper starts Neovim from the repository root,
  so `$v nvim "$RUN" --headless '+lua print(vim.fn.filereadable("README.md"))' +qa`
  prints `1`.

## Gotchas

- `nvim` mounts the checkout itself, not the launch-time copy, and Neovim can
  write to it. Check `git status` afterward.
- The helper renames `nvim:stable`, `nvim-cache` and `nvim-state` to run-scoped
  names, so the user's image and volumes stay untouched. Running
  `mise run nvim:build` directly writes the user's `nvim:stable` image.
- The helper builds the Dockerfile directly and calls `nvim_start` headless.
  Report `mise run nvim:build`, the typed `n` alias, keymaps, and rendering as
  unverified.
- The image build runs on the host architecture. CI builds x86_64.
