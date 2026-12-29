# Bash profile

A new Bash session loads `~/.config/shell/profile`, which sets the prompt,
aliases, completion, fzf helpers and key bindings.

## Sub-features

- `shell.startup`: the profile loads to its last line.
- `shell.my-missing`: without `my/bin/my`, Bash skips the integration.
  The next shell picks it up after the build.
- `shell.my-completion`: Tab completes the commands, actions and flags of `my`,
  also after a shortcut such as `my hc`. It never runs what is typed.
- `shell.homebrew`: the first shell loads Homebrew paths. Nested Bash
  reuses the inherited `HOMEBREW_PREFIX`.
- `shell.path`: a login shell, such as a tmux pane, puts the tool directories
  back ahead of the system directories. Other nested shells keep the PATH order.
- `shell.prompt-hook`: an existing scalar `PROMPT_COMMAND` still runs.
- `shell.url-codec`: `urlencode` and `urldecode` handle spaces, literal plus
  signs, and Unicode.
- `shell.extract`: standalone gzip and bzip2 files expand beside the original.
- `shell.alias`: `g` expands to `git`.
- `shell.cd`: Bash handles `cd`, `cd <path>` and `cd -`. The prompt records visits.
  In the interactive profile, `my cd [--] [directory]`, `my cd -` and directory
  selections in `my go` show files, Git status inside a repository and the new path.
- `shell.parent`: `Alt-g` moves to the parent directory, refreshes the prompt,
  and keeps the pending command.
- `shell.dirs`: `Alt-d` runs `my cd` to pick a recent directory and keeps the pending command.
- `shell.history`: `Ctrl-r` starts its picker from the pending text, puts
  recent matches first, and returns the selected command for editing.
- `shell.history-filter`: commands that start with `:`, `cd`, `rm`, `fg` or `bg`
  stay out of the history.
- `shell.readline`: Tab completes names without regard to case and treats `-`
  and `_` alike. The first Tab inserts the shared prefix and lists the
  candidates. Each further Tab puts in the next one. Up and Down cycle through
  history entries that start with the pending text.
- `shell.completion`: Tab completes the subcommands and options of `git`, `gh`,
  `mise`, `docker`, `kubectl` and `npm`, also through their aliases. For other
  commands it completes options from `--help`, unless the command is typed as a
  path, such as `./deploy.sh`.
- `shell.completion-picker`: Shift-Tab picks one of several candidates in fzf.
  Escape leaves the line alone.
- `shell.insert-path`: `Ctrl-t` starts its picker from the word before the
  cursor and replaces that word with the quoted paths of the picked files and
  directories. Escape leaves the line alone.
- `shell.colors`: the prompt, `ls` and the candidate list use Tokyo Night colors.
- `shell.files`: `vim` without arguments, or `Alt-o`, picks a recent file. A single path
  opens the file, creates it if needed, and records it in the recent list.
  Multiple arguments and arguments that start with `-` or `+` go to `$EDITOR`.
- `shell.markdown`: `md [word]` finds Markdown files by path or content.
  Glow opens an existing path or a single result directly. A unique filename
  match takes priority over files that only mention the search term.
  Multiple results open a picker. Zero matches return to the prompt.
- `shell.port-kill`: `my port kill PORT` kills the process that listens on a TCP
  port. With no listener, it prints a message and returns 1.
- `shell.wsl-browser`: when `wslview` is installed, Bash exports
  `BROWSER=wslview`. Without it, Bash leaves the existing environment alone.
- `shell.worktree`: `my wt NAME` creates or reopens a named Git worktree
  under the main checkout, even when called from a linked worktree.
- `shell.direnv`: a new `.envrc` in `~/workspace` requires explicit approval.
- `shell.npm-release-age`: the shell exports npm's seven-day minimum release age.
- `shell.npm-ignore-scripts`: the shell exports npm's setting to skip lifecycle scripts.
- `shell.uv-release-age`: `~/.config/uv/uv.toml` sets uv's seven-day release
  cooldown, also for programs that no shell starts.
- `shell.update-notice`: the prompt says when `~/dotfiles` is behind
  `origin/master`.

## How to get to it (user POV)

- Open a new terminal or tmux pane after installing.
- Type an alias or a function such as `my port kill 8080` at the prompt.
- Press `Alt-d`, `Alt-o`, `Alt-s`, `Alt-g`, `Alt-w`, `Ctrl-r`, `Ctrl-t`, Up,
  Down, Tab or Shift-Tab.
- Enter a directory that has an `.envrc`.

## Driving it with verify.sh

Preconditions: a run from `$v launch`, then `$v term "$RUN"`.

- **Startup:** `$v shot "$RUN" startup` shows a `tester@` prompt and no
  `profile stopped` warning.
- **Missing my binary:** Type `mv ~/dotfiles/my/bin/my /tmp/my; bash -i`.
  Check that startup and `cd /` give no errors. Type
  `mv /tmp/my ~/dotfiles/my/bin/my`. Check that `declare -F my` prints
  nothing. Type `exec bash -i` and check that `declare -F my` prints `my`.
  Type `exit` to leave the nested shell.
- **Completion of my:** Use `$v keys "$RUN" 'my hc cl' Tab` and wait for
  `my hc clean`. Clear the line with `$v keys "$RUN" C-u`. Use
  `$v keys "$RUN" 'my hc rm "$(touch /tmp/ran)" --a' Tab` and wait for
  `--all`, then clear the line. `$v exec "$RUN" 'ls /tmp/ran'` finds no file.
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
- **Aliases.** Type `alias cd 2>/dev/null || type g`. Wait for
  `^g is aliased to .git.$`.
- **npm release age:** `$v type "$RUN" 'printenv NPM_CONFIG_MIN_RELEASE_AGE'`,
  then `$v wait "$RUN" '^7$'` and `$v shot "$RUN" npm-release-age`.
- **npm scripts and uv release age:**
  `$v type "$RUN" 'printenv NPM_CONFIG_IGNORE_SCRIPTS; cat ~/.config/uv/uv.toml'`.
  Wait for `^true$` and `^exclude-newer = "7 days"$`. Capture both lines with
  `$v shot "$RUN" package-guards`.
- **Bash directory changes.** Type `clear; cd ~/dotfiles/docs` and wait for
  `^tester@~/dotfiles/docs \[`. Check `$v shot "$RUN" cd` for a prompt without a
  listing, Git status or a separate path line. Confirm the visit with
  `$v exec "$RUN" 'grep -Fx /home/tester/dotfiles/docs ~/.mydirs'`.
  Type `cd` and wait for `^tester@~ \[`. Type `clear; cd -` and wait for
  `^/home/tester/dotfiles/docs$`. Only the path appears before the prompt.
- **Change directory with my.** Type `clear; cd /tmp` and wait for `^tester@/tmp \[`.
  Type `my cd -- ~/dotfiles/docs` and wait for `^/home/tester/dotfiles/docs$`.
  Check `$v shot "$RUN" my-cd` for `cheatsheets`, `On branch master` and the
  path in that order. Type `clear; my cd -` and wait for `^/tmp$`. Type
  `clear; my cd`, wait for `Directory >` and select `docs` with
  `$v type "$RUN" docs`. Wait for `^tester@~/dotfiles/docs \[` and check
  for the same listing, Git status and path.
  Confirm the pane's path with
  `$v exec "$RUN" 'tmux display-message -p "#{pane_current_path}"'`.
- **Move to the parent.** From `~/dotfiles/docs`, type `clear`. Use
  `$v keys "$RUN" e c h o Space u p M-g`, wait for `tester@~/dotfiles \[`,
  and capture the screen. The prompt shows `~/dotfiles` and still has
  `echo up` on the command line. Press Enter and wait for `^up$`. Type
  `clear; my go docs`, wait for `\[dir\].*/home/tester/dotfiles/docs` and
  press Enter. Check for `cheatsheets`, `On branch master` and
  `/home/tester/dotfiles/docs` before the prompt.
- **Pick a directory:** after the previous step, `$v type "$RUN" 'clear; cd /tmp'`,
  wait for `^tester@/tmp \[`, then use
  `$v keys "$RUN" e c h o Space k e p t M-d`. Wait for `Directory >` from fzf and
  select `docs` with `$v type "$RUN" 'docs'`. The new prompt shows
  `~/dotfiles/docs` and the pending line still contains `echo kept`. Press
  Enter and wait for `^[[:space:]]*kept$`. Check that the picker showed the
  same listing, Git status and path as `my cd`. Confirm the pane's directory with
  `$v exec "$RUN" 'tmux display-message -p "#{pane_current_path}"'`. It prints
  `/home/tester/dotfiles/docs`. Type `echo kept` again, press `Alt-d`, and
  press Escape. Confirm the directory and pending text stay the same. Press
  Ctrl-u to clear the line. If the terminal redraw hides the pending text,
  type this binding before repeating the check.

  ```sh
  $v type "$RUN" 'bind -x '\''"\C-x\C-t": printf "%s\\n" "$READLINE_LINE" > /tmp/verify-readline-buffer'\'''
  ```

  After selecting a directory or pressing Escape, press Ctrl-x Ctrl-t.
  Check the line with `$v exec "$RUN" 'grep -Fx "echo kept" /tmp/verify-readline-buffer'`.
- **Pick from history.** At the Bash prompt, seed two history entries with
  `history -s "echo HIST_AUDIT older"; history -s "echo HIST_AUDIT newer"`.
  Use `$v keys "$RUN" e c h o Space H I S T _ A U D I T C-r`.
  Confirm that the search starts with `echo HIST_AUDIT` and the newer
  entry appears first. Select it. The full command should appear at the
  prompt. Press Enter and wait for `^HIST_AUDIT newer$`.
- **Readline.** Create an empty test directory containing `Documents/` and
  enter it. Use `$v keys "$RUN" e c h o Space d o c Tab` and check that
  the line reads `echo Documents/`. Clear the line. Type `echo HIST_AUDIT`
  with `$v keys` and press Up twice. The line should move from the newer matching command to
  the older one. Down should return to the newer match. Clear the line with
  `$v keys "$RUN" C-e C-u`. Up leaves the cursor after the typed text, so
  Ctrl-u alone keeps the rest of the line.
- **Tab cycling.** Create two names that share a prefix, then press Tab four
  times and capture the screen after each.

  ```sh
  $v exec "$RUN" 'mkdir -p ~/tabs && cd ~/tabs && touch my_file_a my_file_b "picker file"'
  $v type "$RUN" 'builtin cd ~/tabs; clear'
  $v keys "$RUN" 'echo my-f' Tab
  $v shot "$RUN" tab-1
  ```

  The line reads `echo my_file_` with both names listed below it, then
  `echo my_file_a`, `echo my_file_b` and `echo my_file_` again. Press Ctrl-u.
- **Command completion.** Type each text with `$v keys`, press Tab, wait for the
  completed line and press Ctrl-u.

  | Typed                  | Completed                |
  | ---------------------- | ------------------------ |
  | `g chec`               | `g checkout`             |
  | `npm install --save-d` | `npm install --save-dev` |
  | `chrome-devtools sto`  | `chrome-devtools stop`   |
  | `fzf --hei`            | `fzf --height=`          |

- **Pick a completion.** Use `$v keys "$RUN" 'gh pr ' BTab` and wait for `^>`.
  Type `crte` and wait for `gh pr create`, which stays at the prompt. Press
  Ctrl-u. Open the picker again, press Escape, and check that the line still
  reads `gh pr`. Press Ctrl-u.
- **Insert a path.** In `~/tabs`, use `$v keys "$RUN" 'echo pick' C-t` and wait
  for `^> pick`, which shows the typed word in the picker. Press Escape and
  check that the line still reads `echo pick`. Press Ctrl-t again, wait for
  `^> pick`, press Enter and wait for `echo picker. file`, where the dot stands
  for the backslash. Press Enter and wait for `^picker file$`.
- **Colors.** Type `clear; ls`. Each count must be at least 1. The first color is
  the blue of the user name, the second the cyan of the directory.

  ```sh
  $v exec "$RUN" 'tmux capture-pane -e -p | grep -cF "38;2;122;162;247" &&
    tmux capture-pane -e -p | grep -cF "38;2;125;207;255"'
  $v type "$RUN" 'clear; [[ $LS_COLORS == *"38;2;"* ]] && printf "ls_%s\n" colors_ok'
  $v wait "$RUN" '^ls_colors_ok$'
  ```

- **History filter.** Type `: hist_skip`, `echo hist_keep` and `clear`. Then
  `$v exec "$RUN" 'grep -c "^: hist_skip" ~/.bash_history; grep -c "^echo hist_keep" ~/.bash_history'`
  prints `0` and `1`.
- **Kill a port listener.** Start a listener in the run. Connect to it from
  the terminal's shell, so the shell also holds the port.

  ```sh
  $v exec "$RUN" 'nohup python3 -m http.server 8765 >/dev/null 2>&1 & sleep 1'
  $v type "$RUN" 'clear; exec 7<>/dev/tcp/127.0.0.1/8765; my port kill 8765; echo "pk1=$?"'
  $v wait "$RUN" '^pk1=0$'
  $v type "$RUN" 'clear; my port kill 8765; echo "pk2=$?"; exec 7>&-'
  $v wait "$RUN" '^pk2=1$'
  $v exec "$RUN" '! lsof -iTCP:8765 -sTCP:LISTEN'
  ```

  The first call kills only the listener, so the shell prints `pk1=0`. The
  second prints `my port: no visible listener on TCP port 8765`.
- **Pick a file:** Keep the default `EDITOR=vi`.
  Create a disposable file whose contents can serve as a screen marker.
  Open it, wait for `^VERIFY RECENT FILE body$`, then quit with `:q`.
  Run the picker and capture its candidate.

  ```sh
  $v exec "$RUN" 'printf "%s\n" "VERIFY RECENT FILE body" > ~/verify-recent-file.txt'
  $v type "$RUN" 'my open /home/tester/verify-recent-file.txt'
  ```

  Type `clear; (set -u; vim)` after quitting the editor.

  ```sh
  $v wait "$RUN" '^[^[:alnum:][:space:]/]+[[:space:]]+/home/tester/verify-recent-file[.]txt$'
  $v shot "$RUN" recent-file
  ```

  Press Enter to reopen the file. Wait for
  `^VERIFY RECENT FILE body$` and type `:q` to return to Bash. Type `clear`,
  press `Alt-o` and check that the same picker opens the file. Then confirm that
  the editor read the terminal, not the picker's pipe, which leaves the terminal
  without output processing:
  `$v exec "$RUN" '! stty -a <"$(tmux display-message -p "#{pane_tty}")" | grep -qw -- -opost'`.
- **Vim arguments.** Keep the default `EDITOR=vi`. Create two files in the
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
  `$v type "$RUN" 'builtin cd ~/dotfiles/docs/cheatsheets && md tigrc'`. Wait
  for `2/2` in the picker, which lists `README.md` and `tig.md`. Pick one with
  `$v type "$RUN" 'tig'`, then `$v wait "$RUN" 'Glow .*tig[.]md'` and
  `$v shot "$RUN" markdown`. The page shows rendered headings, not `ESC[`
  codes. Press `q` to return to Bash.
- **Single Markdown match.** In the same directory, type
  `clear; md '^tig[.]md$'`. Wait for `Glow .*tig[.]md` and press `q`.
  Type `clear; md zz-verify-empty-zz; printf "no match returned\n"` and
  wait for `^no match returned$`. Type `md tig` and confirm Glow opens
  `tig.md` directly even though `README.md` mentions it. Press `q`.
  In a disposable directory, create `-notes.md` and type `md -notes.md`.
  Confirm Glow opens that file. Press `q` to return to Bash.
- **WSL browser variable.** Run the following from the installed run.

  ```sh
  $v exec "$RUN" 'env -i HOME="$HOME" TERM=xterm WSL_DISTRO_NAME=verify \
    bash -lc "printenv BROWSER; command -v wslview"'
  ```

  Expect `wslview` followed by its path. Opening the Windows browser requires
  a real WSL session.
- **Reuse a worktree:** Create a test repository and run `my wt sample`
  twice from its root.

  ```sh
  $v exec "$RUN" 'git init -q -b main ~/worktree-check &&
    git -C ~/worktree-check -c user.name=Verifier -c user.email=verifier@example.invalid commit -q --allow-empty -m base'
  $v type "$RUN" 'builtin cd ~/worktree-check && my wt sample && pwd'
  $v wait "$RUN" '^[[:space:]]*/home/tester/worktree-check/[.]worktrees/sample$'
  $v type "$RUN" 'clear; builtin cd ~/worktree-check && my wt sample && printf "reused\n"'
  $v wait "$RUN" '^[[:space:]]*reused$'
  $v exec "$RUN" 'git -C ~/worktree-check worktree list --porcelain &&
    tmux display-message -p "#{pane_current_path}"'
  ```

  Expect one entry for branch `sample` and a pane in
  `/home/tester/worktree-check/.worktrees/sample`. From there, type
  `my wt child && pwd`. Expect `.worktrees/child` alongside
  `.worktrees/sample` under the main checkout. Confirm both paths with
  `git worktree list --porcelain`.
- **Approve a workspace environment.** Under `~/workspace/verify-direnv`,
  create `.envrc` containing `export VERIFY_DIRENV=loaded`. Enter the directory.
  Confirm direnv reports the file is blocked and `printenv VERIFY_DIRENV`
  exits 1. Run `direnv allow`, then `printenv VERIFY_DIRENV` at the next prompt.
  Expect `loaded`.
- **Update notice:** the container's `~/dotfiles` has no remote, so add a local
  `origin` that is one commit ahead:

  ```sh
  $v exec "$RUN" 'git clone -q --bare . ~/origin.git && git remote add origin ~/origin.git &&
    git -c user.name=V -c user.email=v@example.invalid commit -q --allow-empty -m next &&
    git push -q origin master && git reset -q --hard HEAD~1 && git fetch -q origin master'
  ```

  Press Enter at the Bash prompt. Use
  `$v wait "$RUN" 'dotfiles: 1 behind, run: mise -C ~/dotfiles run sync'`. Then run
  `$v type "$RUN" 'git -C ~/dotfiles pull -q --ff-only origin master && clear'` and
  confirm with `$v shot "$RUN" updated` that the notice is gone.

## Gotchas

- tmux binds `M-s` in its root table, so Bash never sees `Alt-s` inside tmux.
  Pressing it there proves `tmux.popup`, not the Bash binding.
- With no argument, `cd` goes home and `my cd` opens the directory picker.
- `ls` and `ll` call `ls_color -aCF` and `ls_color -alF`. The helper runs
  GNU ls with `--color=auto`, as `gls` on macOS. Directory changes use the
  same helper when listing files.
- To check Homebrew on macOS, source the profile in Bash with a scratch
  home, Homebrew on PATH, and `HOMEBREW_PREFIX` unset. Check that the first
  source sets the prefix. In a child Bash started with
  `--noprofile --norc`, check that sourcing the profile again leaves the
  inherited PATH unchanged. In a tmux pane, `type -a make git` lists
  the Homebrew commands before the ones in `/usr/bin`.
- A warning that there is no Git user name is expected until someone sets
  `GIT_USER_NAME` in `~/dotfiles/.env` and syncs.
- `EDITOR` is the host's `vi`. Use the [Neovim recipe](./neovim.md) for `n`.
- `Alt-w` needs a Docker daemon, which the container does not have.
