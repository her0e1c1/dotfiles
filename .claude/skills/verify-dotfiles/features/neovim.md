# Containerized Neovim

On macOS with `NEOVIM_IMAGE=on`, the neovim sync step links the
`neovim/bin/nvim` launcher to `~/.local/bin/nvim`, so `n` and `nvim` run it. It
starts Neovim in the `nvim:stable` image with the current directory and the
entries under `neovim/lua` mounted, and refuses a file outside the current
directory. Other machines run the `nvim` they install, if any.

## Sub-features

- `nvim.modules`: every Lua module in the repository loads.
- `nvim.cwd`: Neovim sees the files in the current directory.
- `nvim.outside-cwd`: the launcher stops, before starting Docker, on a file
  outside the current directory.
- `nvim.lock`: the installed plugins and their commits match `lazy-lock.json`.
- `nvim.markdown`: `<leader>m` opens a full-screen Glow preview of the saved file.
- `nvim.picker-ignores`: the default file and grep pickers respect project
  ignore rules and include hidden files.

## How to get to it (user POV)

- Type `n [args...]` or `nvim [args...]` at the Bash prompt.
- Build the image with `mise run nvim:build` from the repository root.
- Open a saved Markdown file and press `<leader>m`. Press `q` to close Glow.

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
- **Outside the current directory:** run `neovim/bin/nvim /etc/hosts` and
  `neovim/bin/nvim ../x` from the repository root. Each exits 1 with
  `is outside` and starts no container.
- **Markdown preview:** Use a disposable terminal with the installed launcher
  and isolated Docker resources. Open a saved Markdown file with `n` and press
  `<leader>m`. Confirm Glow fills the editor and the rendered text remains
  visible after resizing. Press `q` and confirm the editor returns to the file.
- **Project ignore rules.** In the same disposable terminal, work from a
  temporary Git repository. Add `__pycache__/` to `.gitignore`. Put the text
  `verify_picker_marker` in `__pycache__/skip.pyc`, `keep.pyc`, and
  `.visible.txt`. Open a root-level file with `n`.
  Press `<leader><space>` to open the file picker. Confirm that the results
  include `keep.pyc` and `.visible.txt` and omit `skip.pyc`. Press Escape.
  If the picker stays open, press Escape again. Press `<leader>/` and search
  for `verify_picker_marker`. Expect exactly two matches, one in `keep.pyc`
  and one in `.visible.txt`.

## Gotchas

- `nvim` mounts the checkout itself, not the launch-time copy, and Neovim can
  write to it. Check `git status` afterward.
- The helper renames `nvim:stable`, `nvim-cache` and `nvim-state` to run-scoped
  names, so the user's image and volumes stay untouched. Running
  `mise run nvim:build` directly writes the user's `nvim:stable` image.
- The helper builds the Dockerfile directly and calls the launcher without a
  terminal. Report `mise run nvim:build`, the typed `n` alias, and interactive
  keymaps and rendering as unverified unless you exercise them separately.
- The image build runs on the host architecture. CI builds x86_64.
