# Tig

The installed `~/.tigrc` adds fzf pickers for tracked files and directories.
Use them to edit a file, open its blame view, or start Tig in a directory. It
also adds keys that run Git commands on the selected commit, branch or file.

## Sub-features

- `tig.edit`: open the selected file in `vi` from the main view.
- `tig.blame`: open the selected file in Tig's blame view.
- `tig.directory`: start Tig in the selected directory.
- `tig.cancel`: return to the current view when you cancel a picker.
- `tig.clipboard`: `Alt-Shift-c` copies the selected commit ID using `pbcopy`
  on macOS or `clip.exe` on WSL. Tig reports a failed copy when the command
  is missing or rejects the input.
- `tig.branch`: `b` in the main view creates and checks out a branch at the
  selected commit. `dd` in the refs view deletes the selected branch without a
  prompt.
- `tig.confirm`: some keys, such as `S` for a soft reset, ask before they run.

## How to get to it (user POV)

- Run `tig` inside a Git repository with at least one commit.
- In the main view, press `e`. Press `f` for blame or `Alt-d` for directories.

## Driving it with verify.sh

Use a run from `$v launch`. Run `$v doctor "$RUN"`, then create a test
repository with one tracked path containing spaces.

```sh
$v exec "$RUN" 'git init -q -b main ~/tig-check &&
  mkdir -p "$HOME/tig-check/space dir" &&
  printf "%s\n" "TIG PICKER FIXTURE" > "$HOME/tig-check/space dir/file name.txt" &&
  git -C ~/tig-check add . &&
  git -C ~/tig-check -c user.name=Verifier -c user.email=verifier@example.invalid commit -qm "Tig picker fixture"'
$v term "$RUN"
$v type "$RUN" 'builtin cd ~/tig-check && tig'
$v wait "$RUN" 'Tig picker fixture'
$v shot "$RUN" tig-main
```

- **Edit.** Use `$v keys "$RUN" e` and wait for `file name[.]txt`. Press
  Enter and wait for `^TIG PICKER FIXTURE` in Vim. Capture the screen with
  `$v shot "$RUN" tig-edit`. Type `:q` and wait for the commit title.
- **Blame.** Press `f`, wait for `file name[.]txt`, and press Enter. The blame
  view shows `TIG PICKER FIXTURE` with commit attribution. Wait for that text,
  then capture it with `$v shot "$RUN" tig-blame`. Press `q` and wait for the
  commit title.
- **Directory.** Use `$v keys "$RUN" M-d` and wait for `space dir`. Press
  Enter and wait for the commit title in the nested Tig. Confirm its directory
  from the container.

  ```sh
  $v exec "$RUN" 'for pid in $(pgrep -x tig); do readlink "/proc/$pid/cwd"; done |
    grep -Fx "$HOME/tig-check/space dir"'
  ```

  Press `q`. Both views show the commit title, so poll until only the original
  Tig remains.

  ```sh
  $v exec "$RUN" 'for i in $(seq 25); do
    test "$(pgrep -x tig | wc -l)" -eq 1 && exit 0; sleep 0.2; done; exit 1'
  ```

- **Cancel.** Press `e`, wait for the file candidate, then press Escape.
  Wait for the commit title and capture `$v shot "$RUN" tig-cancel`. Confirm
  that the picker exited with `$v exec "$RUN" '! pgrep -x fzf'`. Repeat with
  `f` and `M-d`. Press `q`,
  wait for the Bash prompt with `$v wait "$RUN" '\]\$ *$'`, and confirm with
  `$v exec "$RUN" '! pgrep -x tig'` that Tig exited.

- **Copy a commit ID.** Run `$v type "$RUN" 'builtin cd ~/tig-check && tig'`
  and wait for `Tig picker fixture`. On Ubuntu without either clipboard
  command, press `M-C` and wait for `copy failed: <id>`. Press Enter to
  open the commit's diff and wait for `^[+]TIG PICKER FIXTURE`, which only the
  diff shows. Install a recording `clip.exe` in the disposable
  home, then press `M-C` from the diff view.

  ```sh
  $v exec "$RUN" 'mkdir -p ~/.local/bin
    printf "%s\n" "#!/bin/sh" "cat > \"\$HOME/tig-clipboard\"" > ~/.local/bin/clip.exe
    chmod +x ~/.local/bin/clip.exe'
  $v keys "$RUN" M-C
  $v wait "$RUN" 'copied [[:xdigit:]]{40}'
  $v exec "$RUN" 'printf %s "$(git -C ~/tig-check rev-parse HEAD)" | cmp - "$HOME/tig-clipboard"'
  ```

  Select the fixture commit at `HEAD` for the comparison. The recording
  command checks the binding and exact bytes. A native clipboard check
  requires macOS or WSL. To check a command that rejects the input, make
  `clip.exe` run `touch ~/clip-ran; exit 1`, press `M-C`, wait for
  `copy failed:`, and check that `~/clip-ran` exists. Press `q`.
- **Branches.** In the main view, press `b`, wait for `Enter branch name:` and
  type `probe`. `$v exec "$RUN" 'git -C ~/tig-check branch --show-current'`
  prints `probe`. Press `q`, create a branch, and start Tig again, because an open
  refs view does not show new branches.

  ```sh
  $v exec "$RUN" 'git -C ~/tig-check branch victim'
  $v type "$RUN" 'clear; tig'
  $v wait "$RUN" 'Tig picker fixture'
  $v keys "$RUN" r
  $v wait "$RUN" 'victim'
  $v type "$RUN" '/victim'
  $v keys "$RUN" d d
  $v exec "$RUN" 'test -z "$(git -C ~/tig-check branch --list victim)"'
  ```

- **Confirm.** Press `q` to return to the main view, press `S`, and wait for
  `git reset --soft`. Press `n`.

## Gotchas

- The directory picker lists the directory of each tracked file in the whole
  repository, including `.`, even when Tig starts in a subdirectory. A
  directory that holds only subdirectories, such as `a` for `a/b/file`, is not
  listed.
- In views other than the main view, `e` edits the current file when available.
