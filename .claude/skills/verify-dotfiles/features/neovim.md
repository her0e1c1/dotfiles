# Containerized Neovim

`n` runs the installed `~/.local/bin/nvim` launcher. It starts Neovim in the
`nvim:stable` image with the current directory and `neovim/nvim` mounted as
the config directory. When the image is unavailable, the launcher runs `vi`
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

Preconditions: a run from `$v launch`. `nvim` and `nvim-term` run on the
host's Docker, not inside the run's container. The first call builds a
run-scoped image, which downloads Neovim and its plugins. `nvim-term` also
needs tmux on the host.

- **Modules:** `$v nvim "$RUN" --headless -l neovim/check-modules.lua` exits 0
  with no `FAIL` line.
- **Plugin lock:** `$v nvim "$RUN" --headless -l neovim/check-lock.lua` exits 0
  with no `FAIL` line.
- **Startup:** `$v nvim "$RUN" --headless -S neovim/check-startup.lua` exits 0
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

- **Markdown preview:** Start a terminal on the host with
  `$v nvim-term "$RUN"`. Its Bash runs `nvim` as the launcher with the run's
  image and volumes, and `HOME` is a scratch directory in the run. Until
  `$v term "$RUN"`, the `type`, `keys`, `wait`, `shot` and `resize` commands
  drive this terminal. Open a Markdown fixture and press `<leader>m`.

  ```sh
  $v nvim-term "$RUN"
  $v type "$RUN" 'mkdir -p ~/glow-check && cd ~/glow-check && printf "# Glow fixture\n\nGLOW PREVIEW MARKER\n" > note.md && nvim note.md'
  $v wait "$RUN" 'NORMAL .*note[.]md' 60
  $v keys "$RUN" Space m
  $v wait "$RUN" '^[^#]*Glow fixture'
  $v shot "$RUN" glow-preview
  ```

  Glow fills the screen and shows the heading without `#`, above
  `GLOW PREVIEW MARKER`. Run `$v resize "$RUN" 100 30`, then capture the
  screen again. The page keeps its text at the new size. Press `q`, wait for
  `# Glow fixture` in the editor, and type `:qa` to return to Bash.
- **Project ignore rules.** In the same terminal, build a temporary Git
  repository that ignores `__pycache__/`. Put the same text in an ignored
  file, an unignored `.pyc` file and a hidden file, then open a root-level
  file.

  ```sh
  $v type "$RUN" 'mkdir -p ~/picker-check/__pycache__ && cd ~/picker-check && git init -q && printf "__pycache__/\n" > .gitignore && for f in __pycache__/skip.pyc keep.pyc .visible.txt; do echo verify_picker_marker > "$f"; done && nvim .gitignore'
  $v wait "$RUN" 'NORMAL .*[.]gitignore' 60
  $v keys "$RUN" Space Space
  $v wait "$RUN" 'keep[.]pyc'
  $v shot "$RUN" picker-files
  ```

  The results include `keep.pyc` and `.visible.txt` and omit `skip.pyc`.
  Press Escape. If the picker stays open, press Escape again. Press
  `$v keys "$RUN" Space /` and type the search with
  `$v keys "$RUN" verify_picker_marker`. Wait for `2/2` and capture the
  screen. Expect exactly two matches, one in `keep.pyc` and one in
  `.visible.txt`. Press Escape until the picker closes, then type `:qa`.

## Gotchas

- `nvim` mounts the checkout itself, not the launch-time copy, and Neovim can
  write to it. Check `git status` afterward.
- The helper renames `nvim:stable`, `nvim-cache` and `nvim-state` to run-scoped
  names, so the user's image and volumes stay untouched. Running
  `mise run nvim:build` directly writes the user's `nvim:stable` image.
- The helpers build the Dockerfile directly. `nvim` calls the launcher without
  a terminal. `nvim-term` runs a Bash that skips the installed profile,
  because the profile would put the real `docker` ahead of the shim, so type
  `nvim`, not `n`. Report `mise run nvim:build`, the `neovim` sync step and the
  typed `n` alias as unverified.
- The launcher makes `Ctrl-q q` Docker's detach key. In `nvim-term`,
  `Ctrl-q q` leaves Neovim running in a detached container instead of reaching
  it. `cleanup` removes that container.
- The image build runs on the host architecture. CI builds x86_64.
