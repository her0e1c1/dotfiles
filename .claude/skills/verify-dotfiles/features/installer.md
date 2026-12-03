# Install and sync

The installer links every file under `home/` to the same path under `~`,
installs the target's packages and makes Bash the login shell. Running it again
resyncs, and the repository wins over local files. `~/.bash_profile` is the
exception: it stays a local file, and the installer only adds `source ~/.bashrc`.

## Sub-features

- `install.full`: a first `wsl` install completes and writes `.env`.
- `install.saved-target`: a later run without arguments uses the saved target.
- `install.overwrite`: a resync replaces a local file with the repository link.
- `install.directories`: a resync keeps local skills and stops when a directory
  is where a link belongs.
- `install.bash-profile`: a resync keeps local lines in `~/.bash_profile`.
- `install.shell`: the login shell becomes `/bin/bash`.
- `install.phases`: `--phase` runs only that phase's steps.
- `install.errors`: a bad target, option, phase or step stops with a message.
- `install.macos-dotfiles`: the macOS `dotfiles` and `vscode` steps link files.

## How to get to it (user POV)

- `./scripts/install.sh <target>` or `./scripts/install.sh` in the checkout.
- `./scripts/install.sh --step NAME`, repeatable.
- `./scripts/install.sh --phase install|sync|sudo`, repeatable.
- `mise run sync`, `install`, `sudo` or `update`.
- `curl .../scripts/install.sh | bash -s <target>` on a new machine.

## Driving it with verify.sh

Preconditions: a run from `$v launch --fresh`.

- **First install:** `$v exec "$RUN" './scripts/install.sh wsl'` ends with
  `Install completed!` and `[exit 0]`.
- **Saved target:** `$v exec "$RUN" 'cat .env'` prints `TARGET=wsl`. Then
  `$v exec "$RUN" './scripts/install.sh --step dotfiles'` prints `Target: wsl`.
- **Links:**
  `$v exec "$RUN" 'readlink ~/.profile ~/.tmux.conf ~/.claude/skills/confirm-typo'`
  prints three paths under `/home/tester/dotfiles/home/`.
- **Local skills stay:**
  `$v exec "$RUN" 'mkdir -p ~/.claude/skills/local && ./scripts/install.sh --step dotfiles && ls ~/.claude/skills'`
  lists `confirm-typo` and `local`.
- **Directory in the way:**
  `$v exec "$RUN" 'rm ~/.tigrc && mkdir ~/.tigrc && ./scripts/install.sh --step dotfiles'`
  prints `/home/tester/.tigrc is a directory` and `[exit 1]`. Then
  `$v exec "$RUN" 'rmdir ~/.tigrc && ./scripts/install.sh --step dotfiles'`
  succeeds.
- **Overwrite:**
  `$v exec "$RUN" 'rm ~/.vimrc && echo local >~/.vimrc && ./scripts/install.sh --step dotfiles && readlink ~/.vimrc'`
  ends with the repository path.
- **Local `.bash_profile`:**
  `$v exec "$RUN" 'echo "# local" >>~/.bash_profile && ./scripts/install.sh --step dotfiles && cat ~/.bash_profile && test ! -L ~/.bash_profile'`
  prints `source ~/.bashrc` once, then `# local`.
- **Login shell:** `$v exec "$RUN" 'getent passwd tester'` ends with
  `/bin/bash`. The image creates the user with `/bin/sh`.
- **Phases:** `$v exec "$RUN" './scripts/install.sh --phase sync'` prints
  `linked:` lines and no `apt` output.
- **Errors:** `$v exec "$RUN" './scripts/install.sh nope'` prints
  `Invalid target` and `[exit 1]`. `--step nope` prints `Unknown step`.
  `--phase nope` prints `No nope steps`. `--phase sync --step dotfiles` prints
  `not both`. `macos` prints `macos requires macOS`.
- **macOS links:** on a Mac, `$v macos-dot "$RUN"` runs both steps into a
  scratch `HOME` and lists each link, including
  `Library/Application Support/Code/User/settings.json`.
- **Doctor:** `$v doctor "$RUN"` now reports `ok: dotfiles are linked`.

## Gotchas

- `exec` returns the command's status, so an expected failure makes `exec` fail.
- Each entry in `home/.claude/skills` is a symlink and is linked as a symlink.
- The piped `curl` entry point clones `master` from GitHub, so it cannot prove
  uncommitted or unmerged changes. Report it as unverified.
- The `mise` entry points are not covered: the image has no mise.
- Target selection on macOS prompts on `/dev/tty` and is not covered.
- `.env` in your checkout is ignored and never reaches the container.
