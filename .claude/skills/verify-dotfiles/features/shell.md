# Bash profile

A new Bash session loads `.profile`, which sets the prompt, aliases, fzf
helpers and key bindings.

## Sub-features

- `shell.startup`: the profile loads to its last line.
- `shell.homebrew`: the first shell loads Homebrew paths. Nested Bash
  reuses the inherited `HOMEBREW_PREFIX`.
- `shell.prompt-hook`: an existing scalar `PROMPT_COMMAND` still runs.
- `shell.url-codec`: `urlencode` and `urldecode` handle spaces, literal plus
  signs, and Unicode.
- `shell.extract`: standalone gzip and bzip2 files expand beside the original.
- `shell.alias`: aliases such as `g` and `cd` resolve to their targets.
- `shell.cd`: `cd <path>` and `cd -` list the directory and record it in history.
- `shell.parent`: `Alt-g` moves to the parent directory, refreshes the prompt,
  and keeps the pending command.
- `shell.dirs`: `Alt-d` picks a recent directory.
- `shell.files`: `vim` without arguments picks a recent file. A single path
  opens the file, creates it if needed, and records it in the recent list.
  Multiple arguments and arguments that start with `-` or `+` go to `$EDITOR`.
- `shell.markdown`: `md [word]` finds Markdown files by path or content.
  Glow opens a single match directly. Multiple matches open a picker, and
  zero matches return to the prompt.
- `shell.wsl-browser`: when `wslview` is installed, Bash exports
  `BROWSER=wslview`. Without it, Bash leaves `BROWSER` unset.
- `shell.worktree`: `git_worktree NAME` creates or reopens a named Git worktree.
- `shell.npm-release-age`: the shell exports npm's seven-day minimum release age.
- `shell.npm-ignore-scripts`: the shell exports npm's setting to skip lifecycle scripts.
- `shell.uv-release-age`: the shell exports uv's seven-day release cooldown.
- `shell.update-notice`: the prompt says when `~/dotfiles` is behind
  `origin/master`.

## How to get to it (user POV)

- Open a new terminal or tmux pane after installing.
- Type an alias at the prompt.
- Press `Alt-d`, `Alt-o`, `Alt-s`, `Alt-g` or `Ctrl-r`.

## Driving it with verify.sh

Preconditions: a run from `$v launch`, then `$v term "$RUN"`.

- **Startup:** `$v shot "$RUN" startup` shows a `tester@` prompt and no
  `.profile stopped` warning.
- **Prompt hook:** Type `PROMPT_COMMAND='echo VERIFY_PRESET_HOOK' bash -i`.
  Wait for `^[[:space:]]*VERIFY_PRESET_HOOK$`, then type
  `clear; echo VERIFY_SECOND_PROMPT`. Capture both markers and the `tester@` prompt. Type `exit` to leave the
  nested Bash shell.
- **URL codec:** Type `urlencode 'a +日本'` and wait for
  `^a[+]%2B%E6%97%A5%E6%9C%AC$`. Type
  `urldecode 'a+%2B%E6%97%A5%E6%9C%AC'` and wait for `^[[:space:]]*a [+]日本$`.
- **Standalone archives:** Use `$v exec` to pipe known text into gzip and bzip2 in a
  disposable directory. Save the output as two archives. Type `extract` with each archive path. Read the
  expanded files through `$v exec` and confirm the archives remain. An
  existing file with an unsupported extension prints `Unknown archive format`
  to stderr and returns 1.
- **Aliases:** `$v type "$RUN" 'type cd g'`, then
  `$v wait "$RUN" 'aliased to .fzf_select_dir'`.
- **npm release age:** `$v type "$RUN" 'printenv NPM_CONFIG_MIN_RELEASE_AGE'`,
  then `$v wait "$RUN" '^7$'` and `$v shot "$RUN" npm-release-age`.
- **npm scripts and uv release age:**
  `$v type "$RUN" 'printenv NPM_CONFIG_IGNORE_SCRIPTS UV_EXCLUDE_NEWER'`.
  Wait for `^true$` and `^7 days$`. Capture both lines with
  `$v shot "$RUN" package-guards`.
- **Change directory:** `$v type "$RUN" 'cd /home/tester/dotfiles/docs'`, then
  `$v wait "$RUN" '^/home/tester/dotfiles/docs'` and `$v shot "$RUN" cd`. The
  listing shows `cheatsheets` and `setup`. Confirm with
  `$v exec "$RUN" 'cat ~/.mydirs'`.
- **Return to the previous directory.** After the first directory change,
  type `cd /tmp` and wait for `^/tmp$`. Type `clear; cd -` and wait for
  `^/home/tester/dotfiles/docs$`. Read the active pane's path with
  `tmux display-message -p "#{pane_current_path}"` through `$v exec`.
- **Move to the parent.** From `~/dotfiles/docs`, type `clear`. Use
  `$v keys "$RUN" p w d M-g` and capture the screen. The prompt shows
  `~/dotfiles` and still has `pwd` on the command line. Press Enter and
  wait for `^/home/tester/dotfiles$`. Return to `~/dotfiles/docs` before
  checking the directory picker.
- **Pick a directory:** after the previous step, `$v type "$RUN" 'clear; cd /tmp'`,
  wait for `^/tmp$`, then `$v keys "$RUN" M-d`. Wait for `/tmp >` from fzf, type
  the filter with `$v type "$RUN" 'docs'`, and wait for
  `^/home/tester/dotfiles/docs$`. Confirm the active pane's directory with
  `$v exec "$RUN" 'tmux display-message -p "#{pane_current_path}"'`. It prints
  `/home/tester/dotfiles/docs`.
- **Pick a file:** Keep the default `EDITOR=nvim`. The installed launcher
  runs `vi` in this container.
  `$v type "$RUN" 'open_file /home/tester/dotfiles/README.md'`, wait for
  `Run one of these commands`, quit with `$v type "$RUN" ':q'`, then
  `$v type "$RUN" 'clear; (set -u; vim)'`. Wait for the file candidate
  and save the screen.

  ```sh
  $v wait "$RUN" '^[^[:alnum:][:space:]/]+[[:space:]]+/home/tester/dotfiles/README[.]md$'
  $v shot "$RUN" recent-file
  ```

  Press Enter to reopen the file. Wait for
  `Run one of these commands` and type `:q` to return to Bash.
- **Vim arguments.** Keep the default `EDITOR=nvim`. Create two files in the
  disposable home.

  ```sh
  $v exec "$RUN" 'mkdir -p ~/vim-check &&
    printf "%s\n" "first fixture line" "VIM SECOND LINE" > ~/vim-check/first.txt &&
    printf "%s\n" "SECOND FIXTURE" > ~/vim-check/second.txt'
  $v type "$RUN" 'builtin cd ~/vim-check; vim +2 first.txt second.txt'
  $v wait "$RUN" 'VIM SECOND LINE'
  $v type "$RUN" ':echo line(".") . " " . argc()'
  $v wait "$RUN" '^2 2[[:space:]]'
  $v shot "$RUN" vim-arguments
  ```

  The two values show the current line and the argument count. Type `:qa`
  to return to Bash. Type `vim --version | head -n 1` and wait for
  `^VIM - Vi IMproved`.
  Then type `vim "new file.txt"` and quit after the file opens. Confirm the
  option created no file and the recent list contains the new file's path.

  ```sh
  $v exec "$RUN" 'test ! -e "$HOME/vim-check/--version" &&
    test -f "$HOME/vim-check/new file.txt" &&
    grep -Fx "$HOME/vim-check/new file.txt" ~/.recent_files'
  ```
- **Read Markdown:**
  `$v type "$RUN" 'builtin cd ~/dotfiles/docs/cheatsheets && md HHKB'`. Wait
  for `2/2` in the picker, which lists `README.md` and `hhkb.md`. Pick one with
  `$v type "$RUN" 'hhkb'`, then `$v wait "$RUN" 'Glow .*hhkb[.]md'` and
  `$v shot "$RUN" markdown`. The page shows rendered headings, not `ESC[`
  codes. Press `q` to return to Bash.
- **Single Markdown match.** In the same directory, type
  `clear; md '^hhkb[.]md$'`. Wait for `Glow .*hhkb[.]md` and press `q`.
  Type `clear; md zz-verify-empty-zz; printf "no match returned\n"` and
  wait for `^no match returned$`.
- **WSL browser variable.** Run the following from the installed run.

  ```sh
  $v exec "$RUN" 'env -i HOME="$HOME" TERM=xterm WSL_DISTRO_NAME=verify \
    bash -lc "printenv BROWSER; command -v wslview"'
  ```

  Expect `wslview` followed by its path. Opening the Windows browser requires
  a real WSL session.
- **Reuse a worktree:** Create a test repository and run `git_worktree sample`
  twice from its root.

  ```sh
  $v exec "$RUN" 'git init -q -b main ~/worktree-check &&
    git -C ~/worktree-check -c user.name=Verifier -c user.email=verifier@example.invalid commit -q --allow-empty -m base'
  $v type "$RUN" 'builtin cd ~/worktree-check && git_worktree sample && pwd'
  $v wait "$RUN" '^[[:space:]]*/home/tester/worktree-check/[.]worktrees/sample$'
  $v type "$RUN" 'clear; builtin cd ~/worktree-check && git_worktree sample && printf "reused\n"'
  $v wait "$RUN" '^[[:space:]]*reused$'
  $v exec "$RUN" 'git -C ~/worktree-check worktree list --porcelain &&
    tmux display-message -p "#{pane_current_path}"'
  ```

  Expect one entry for branch `sample` and a pane in
  `/home/tester/worktree-check/.worktrees/sample`.
- **Update notice:** the container's `~/dotfiles` has no `.git`, so create one
  with a local `origin` that is one commit ahead:

  ```sh
  $v exec "$RUN" 'git init -q -b master && git config user.name t && git config user.email t@t &&
    git add -A && git commit -qm base && git clone -q --bare . ~/origin.git &&
    git remote add origin ~/origin.git && git commit -q --allow-empty -m next &&
    git push -q origin master && git reset -q --hard HEAD~1 && git fetch -q origin master'
  ```

  Press Enter at the Bash prompt. Use
  `$v wait "$RUN" 'dotfiles: 1 behind, run: mise -C ~/dotfiles run sync'`. Then run
  `$v type "$RUN" 'git -C ~/dotfiles pull -q --ff-only origin master && clear'` and
  confirm with `$v shot "$RUN" updated` that the notice is gone.

## Gotchas

- tmux binds `M-s` in its root table, so Bash never sees `Alt-s` inside tmux.
  Pressing it there proves `tmux.popup`, not the Bash binding.
- Interactive `cd` is the `fzf_select_dir` alias. With no argument it opens a
  picker instead of going home.
- `ls` and `ll` call `ls_color -aCF` and `ls_color -alF`. The helper
  supplies `--color=auto` on Linux and `-G` on macOS. Directory changes
  use the same helper when listing files.
- To check Homebrew on macOS, source the profile in Bash with a scratch
  home, Homebrew on PATH, and `HOMEBREW_PREFIX` unset. Check that the first
  source sets the prefix. In a child Bash started with
  `--noprofile --norc`, check that sourcing the profile again leaves the
  inherited PATH unchanged.
- A warning that there is no Git user name is expected until someone sets
  `GIT_USER_NAME` in `~/dotfiles/.env` and syncs.
- The `nvim` launcher uses `vi` when it cannot find the Docker image. Use the
  [Neovim recipe](./neovim.md) for the image-backed editor.
- A Debian machine with only `vim-tiny` reports `E319` for `syntax on` in
  `.vimrc`. The image has full `vim`, so that case is not covered.
- `Alt-w` needs a Docker daemon, which the container does not have.
