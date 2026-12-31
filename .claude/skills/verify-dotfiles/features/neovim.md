# Containerized Neovim

`n` runs the `neovim/bin/nvim` launcher, which the profile puts on `PATH`. It starts Neovim in the
`nvim:stable` image with the Git repository of the current directory, or the
current directory outside Git, and `neovim/nvim` mounted as
the config directory. When the image is unavailable, the launcher runs `vi`
with the same arguments.

## Sub-features

- `nvim.fallback`: without the image, `n FILE` opens the file in `vi`.
- `nvim.modules`: every Lua module in the repository loads.
- `nvim.startup`: Neovim starts without an error, and a directory opens in
  netrw with the repository's key maps.
- `nvim.cwd`: Neovim sees the files in the mounted directory, and the Git
  directory of a linked worktree. The launcher
  follows links and `..`, and rejects file arguments that lead outside that
  directory when using the image. `mise run test` covers these paths with a
  stub `docker`. It forwards option values, `NONE`, and the arguments of a
  `-l` script unchanged, and treats everything after `--` as a file.
- `nvim.pipe`: `git log -p | nvim -` in a terminal shows the piped text, and
  the keyboard works.
- `nvim.lock`: the installed plugins and their commits match `lazy-lock.json`.
- `nvim.markdown`: `<leader>m` opens a full-screen Glow preview of the saved file.
- `nvim.headings`: `<leader>ss` in a Markdown file picks a heading. A `#` line
  in a code block is not listed.
- `nvim.picker-ignores`: the default file and grep pickers respect project
  ignore rules and `~/.config/git/ignore`, and include hidden files.
- `nvim.picker-directory`: a lowercase picker key starts in the directory of
  the current file, and its uppercase key starts in the project root.
- `nvim.directories`: `<leader>j` picks a subdirectory and `<leader>l` lists
  the entries of the current file's directory.
- `nvim.history`: `<leader>fh` lists the netrw directories that the container
  can open, newest first.
- `nvim.dashboard`: without arguments, Neovim shows a dashboard whose keys run
  the pickers in the current directory.
- `nvim.time`: the statusline clock and the netrw listing use the host's time
  zone.
- `nvim.offline`: insert mode completes words without a download, because the
  image holds blink.cmp's fuzzy matcher.
- `nvim.motions`: `s`, `S`, `H`, `L`, `j`, `k`, `n` and `N` keep their Vim
  meaning. Flash starts only from `<leader>sf`.

## How to get to it (user POV)

- Type `n [args...]` or `nvim [args...]` at the Bash prompt.
- Build the image with `mise run nvim:build` from the repository root. The
  launcher also rebuilds it when the Dockerfile, `restore.lua` or
  `lazy-lock.json` changed since the last build.
- Set `NEOVIM_IMAGE=1` in `~/dotfiles/.env` and sync to build it on each sync.
- Open a saved Markdown file and press `<leader>m`. Press `q` to close Glow.
- Press `<leader>`, which is Space, and wait to list the key maps.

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
  that names the file and the directory to open it from.
- **Separate option values.** Pass a socket address and a command before
  an in-checkout file. The first command exits 0 and prints
  `/tmp/dotfiles-verify.sock`, `README.md`, and `## Install` on one line.
  The second command exits 1 and says that the container mounts only the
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
- **Ignore rules.** In the same terminal, build a temporary Git repository
  that ignores `build/`. Put the same text in a file there, a file in a
  worktree under `.worktrees/`, which only `~/.config/git/ignore` ignores, an
  unignored file and a hidden file, then open a root-level file.

  ```sh
  $v type "$RUN" 'mkdir -p ~/picker-check/build ~/picker-check/.worktrees/topic && cd ~/picker-check && git init -q && printf "build/\n" > .gitignore && for f in build/skip.txt .worktrees/topic/copy.txt keep.txt .visible.txt; do echo verify_picker_marker > "$f"; done && nvim .gitignore'
  $v wait "$RUN" 'NORMAL .*[.]gitignore' 60
  $v keys "$RUN" Space Space
  $v wait "$RUN" 'keep[.]txt'
  $v shot "$RUN" picker-files
  ```

  The results include `keep.txt` and `.visible.txt` and omit `skip.txt` and
  `copy.txt`. Press Escape. If the picker stays open, press Escape again. Press
  `$v keys "$RUN" Space /` and type the search with
  `$v keys "$RUN" verify_picker_marker`. Wait for `2/2` and capture the
  screen. Expect exactly two matches, one in `keep.txt` and one in
  `.visible.txt`. Press Escape until the picker closes, then type `:qa`.
- **Picker directory.** In the same terminal, open a file below the root of a
  temporary repository. A root-level file cannot tell the two keys apart.

  ```sh
  $v type "$RUN" 'clear; mkdir -p ~/dirs/sub/deep && cd ~/dirs && git init -q && touch root-only.txt && echo one two > sub/inner.txt && nvim sub/inner.txt'
  $v wait "$RUN" 'NORMAL .*inner[.]txt' 60
  $v keys "$RUN" Space f f
  $v wait "$RUN" '1/1'
  $v shot "$RUN" picker-buffer-dir
  $v keys "$RUN" Escape Escape Space f F
  $v wait "$RUN" '2/2'
  $v shot "$RUN" picker-root
  ```

  The first picker lists only `inner.txt`. The second lists `root-only.txt` and
  `sub/inner.txt`. Press Escape twice.
- **Directory pickers.** From `inner.txt`, press `$v keys "$RUN" Space j` and
  wait for `Subdirectories [(]max depth 1[)]`, which lists `sub/deep`. Press
  Escape twice, press `$v keys "$RUN" Space l` and wait for `Dir Entries`,
  which lists `deep` and `inner.txt`. Press Escape twice.
- **Vim motions.** From `inner.txt`, press `s` and wait for `INSERT`. Flash
  would show jump labels instead. Press Escape and type `:qa!`.
- **Dashboard and netrw.** Type `clear; nvim` and wait for `Find File`. Press
  `o` and wait for `root-only[.]txt`, which netrw lists without its banner.
  Press `?` and wait for `netrw Directory Entries`, which which-key shows for
  the netrw keys. Press Escape and type `:qa`.
- **Directory history.** Open a directory in each of two places. The volume
  keeps both, but each container sees only its own.

  ```sh
  $v type "$RUN" 'clear; mkdir -p ~/h1 ~/h2/sub && cd ~/h1 && nvim .'
  $v wait "$RUN" '^[.][.]/' 60
  $v type "$RUN" ':qa'
  $v wait "$RUN" '^nvim-term[$] *$'
  $v type "$RUN" 'clear; cd ~/h2 && nvim .'
  $v wait "$RUN" '^sub/' 60
  $v keys "$RUN" Space f h
  $v wait "$RUN" 'netrw history'
  $v shot "$RUN" picker-history
  ```

  The picker lists `h2` and omits `h1`. Press Escape twice and type `:qa`.
  Start `nvim .` in `~/h1` again and open the picker. It lists `h1` and omits
  `h2`. Press Escape twice and type `:qa`.
- **Fallback without the image.** The run's container has no Docker. Start
  `$v term "$RUN"`, type `clear; n ~/dotfiles/README.md` and wait for
  `"~/dotfiles/README.md" [0-9]+L`, which Vim prints and Neovim's statusline
  does not. Type `:q`.

## Gotchas

- `nvim` mounts the checkout itself, not the launch-time copy, and Neovim can
  write to it. Check `git status` afterward.
- The helper renames `nvim:stable`, `nvim-cache` and `nvim-state` to run-scoped
  names, so the user's image and volumes stay untouched. Running
  `mise run nvim:build` directly writes the user's `nvim:stable` image.
- The helpers run `neovim/build.sh` with a run-scoped tag. `nvim` calls the launcher without
  a terminal. `nvim-term` runs a Bash that skips the installed profile,
  because the profile would put the real `docker` ahead of the shim, so type
  `nvim`, not `n`. Report `mise run nvim:build`, the `neovim` sync step and `n`
  with the image as unverified.
- The launcher makes `Ctrl-q q` Docker's detach key. In `nvim-term`,
  `Ctrl-q q` leaves Neovim running in a detached container instead of reaching
  it. `cleanup` removes that container.
- The image build runs on the host architecture. CI builds x86_64.
