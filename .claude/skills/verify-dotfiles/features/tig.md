# Tig

The installed `~/.tigrc` adds fzf pickers for tracked files and directories.
Use them to edit a file, open its blame view, or start Tig in a directory.

## Sub-features

- `tig.edit`: open the selected file in `vi` from the main view.
- `tig.blame`: open the selected file in Tig's blame view.
- `tig.directory`: start Tig in the selected directory.
- `tig.cancel`: return to the current view when you cancel a picker.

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

  Press `q` and wait for the commit title in the original view.

- **Cancel.** Press `e`, wait for the file candidate, then press Escape.
  Wait for the commit title and capture `$v shot "$RUN" tig-cancel`.
  Press `q` and confirm the terminal returns to Bash.

## Gotchas

- The directory picker lists directories that contain tracked files.
- In views other than the main view, `e` edits the current file when available.
