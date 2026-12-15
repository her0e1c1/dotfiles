# Containerized Neovim

`n` runs the installed `~/.local/bin/nvim` launcher. It starts Neovim in the
`nvim:stable` image with the current directory and the entries under
`neovim/lua` mounted. When the image is unavailable, the launcher runs `vi`
with the same arguments.

## Sub-features

- `nvim.modules`: every Lua module in the repository loads.
- `nvim.cwd`: Neovim sees the files in the current directory. The launcher
  rejects file arguments outside that directory when using the image. It
  forwards separate values for `--listen`, `--cmd`, `-c`, and `-t`.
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
  prints `1`. From this checkout, run
  `$v nvim "$RUN" --headless /etc/hosts +qa`. Expect exit 1 and a message
  asking you to change to the file's directory first.
- **Separate option values.** Pass a socket address and a command before
  an in-checkout file. The first command exits 0 and prints
  `/tmp/dotfiles-verify.sock`, `README.md`, and `## Install` on one line.
  The second command exits 1 and identifies `/etc/hosts` as outside the
  checkout. The socket lives in the editor container's `/tmp`.

  ```sh
  $v nvim "$RUN" --headless --listen /tmp/dotfiles-verify.sock \
    -c '/^## Install$/' README.md \
    '+lua print(vim.v.servername, vim.fn.expand("%:t"), vim.api.nvim_get_current_line())' +qa!
  $v nvim "$RUN" --headless --listen /tmp/dotfiles-verify.sock /etc/hosts +qa!
  ```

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
