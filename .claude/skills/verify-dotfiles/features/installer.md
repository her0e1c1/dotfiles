# Install and sync

The installer links dotfiles from `home/` under `~`, installs the target's
packages, and makes Bash the login shell. A resync replaces local files at
link destinations. For an existing regular `~/.bash_profile`, the installer
keeps its contents and adds `source ~/.bashrc` when needed. Sync leaves
`~/.profile` alone, because Docker Desktop appends to it, and removes a link
that an earlier sync recorded there. Sync merges `config/claude/settings.json`
into `~/.claude/settings.json`, which stays a local file.

## Sub-features

- `install.full`: a first `wsl` install completes and writes `.env`.
- `install.bootstrap`: on a first clone, bootstrap installs Git when an apt
  system lacks it. On macOS without Command Line Tools, bootstrap runs the
  Homebrew installer before cloning. Piped bootstrap gives the setup phases
  the controlling terminal if one is available.
- `install.saved-target`: a later run without arguments uses the saved target.
  A run fills an empty `TARGET=`, adds a missing target to an existing `.env`,
  or replaces a saved target with a different one that it was given and prints
  `Saved TARGET=...`. All work with LF or CRLF line endings.
- `install.env`: `mise run env` appends missing keys from `.env.example` and
  preserves existing values and comments.
- `install.git-identity`: a dotfiles sync sets Git's identity from `.env`.
- `install.overwrite`: a resync replaces a local file with the repository link.
- `install.directories`: a resync keeps local skills and stops when a directory
  is where a link belongs.
- `install.stale-links`: a resync removes a link that it made for a file that
  `home/` no longer has, also when a directory took its place or it moved into
  a linked directory.
- `install.claude-settings`: a resync sets the repository's keys in
  `~/.claude/settings.json` and keeps every other key.
- `install.bash-profile`: a resync keeps local lines in `~/.bash_profile`, and
  replaces a link into the checkout with a local file.
- `install.linked-parent`: a sync stops when a parent directory such as
  `~/.claude/skills` is a link into the checkout.
- `install.shell`: the WSL target sets `/bin/bash` as the login shell.
- `install.wslu`: `scripts/targets.toml` declares `wslu`, which provides
  `wslview`, as an optional apt package. The apt step installs it where apt
  can find it. On Debian with archives that lack it, check that the first
  clone recipe prints `Skipping wslu, which apt cannot find on this distribution`.
  The install should complete and `command -v wslview` should fail, while
  `command -v xdg-open` succeeds because `xdg-utils` is a required package.
- `install.extra-packages`: `APT_PACKAGES`, `BREW_PACKAGES` and `CASK_PACKAGES`
  in `.env` add packages to the install. Sync installs `NPM_PACKAGES` after
  Node.js. Doctor reports missing packages from all four lists.
  `test/scripts/packages.bats` covers this with stubs.
- `install.mise-tools`: a sync installs the locked global mise tools and the
  `chrome-devtools-cli` skill for Claude Code.
- `install.mise-trust`: the mise tools run in `~/dotfiles`, and in
  `~/repo/dotfiles` and its worktrees, without `mise trust`. Other
  repositories under `~/repo` stay untrusted.
- `install.github-extensions`: sync installs missing GitHub CLI extensions
  after the mise tools. The step requires an authenticated `gh`.
- `install.karabiner`: `KARABINER=1` links the configuration directory as a
  whole. Sync keeps an existing regular directory and warns.
- `install.phases`: each phase script runs only its own steps.
- `install.failed-step`: `sync.sh` and `upgrade.sh` run the steps after a failed
  one, then name it and exit 1. The other phases stop at the first failure, and
  bootstrap stops at a failed phase. `test/scripts/phases.bats` covers this with stubs.
- `install.upgrade`: `upgrade.sh` updates the installed packages, Claude Code
  plugins and GitHub CLI extensions. No other phase does.
- `install.sync-task`: `mise run sync` fast-forwards `~/dotfiles` before
  running its sync script. The repositories step updates the configured
  checkouts and runs their mise sync tasks when present. A pull on a
  checked-out default branch uses Git autostash for tracked edits. If they
  conflict with the pull, the step skips the clone's task, syncs the other
  clones, then fails.
- `install.clean`: `mise run clean` and the configured repository cleanup
  stash tracked changes and untracked files in the main checkouts. The
  stash leaves ignored files such as `.env` in place. Cleanup can also
  delete stale linked worktrees along with their local files. It leaves a
  main checkout alone while a merge, cherry-pick, revert or rebase is in
  progress there. On macOS, `mise run clean` cleans the disk only when less
  than 50 GiB is free, and `mise run clean --force` always does.
- `install.auto-sync`: on macOS, `AUTO_SYNC=1` loads a launch agent that
  runs the clean and sync tasks hourly.
- `install.doctor`: `doctor.sh` reports differences and changes nothing.
- `install.doctor-fix`: `doctor.sh --fix` repairs differences and fails on what
  remains. This includes restoring missing locked mise tools and rebuilding a
  missing or outdated `my` binary. It leaves a wrong login shell or hostname to
  `mise run system`.
- `install.errors`: a bad target, option or step stops with a message, and so
  does a run as root.
- `install.macos-dotfiles`: the macOS `dotfiles` and `vscode` steps link files.
- `install.vscode-first-launch`: on macOS, the VS Code app bundle is enough
  for sync to create the settings link before the first launch.
- `install.vscode-existing`: a VS Code sync preserves an existing regular file
  that differs.
- `install.vscode-wsl`: on WSL, sync copies the settings to VS Code for Windows
  instead of linking them.

## How to get to it (user POV)

- `./scripts/bootstrap.sh <target>` in the checkout.
- `./scripts/install.sh`, `sync.sh`, `system.sh` or `upgrade.sh`, each with
  `--step NAME`, repeatable.
- `mise run sync`, `install`, `system`, `upgrade`, `doctor`,
  `doctor-fix`, or `clean`.
- `mise run env` adds missing `.env` keys.
- `curl .../scripts/bootstrap.sh | bash -s <target>` on a new machine.

## Driving it with verify.sh

Preconditions: a run from `$v launch --fresh`.

- **First install:** `$v exec "$RUN" './scripts/bootstrap.sh wsl'` ends with
  `system completed` and `[exit 0]`. This recipe starts from a copied
  checkout with Git already installed.
- **First clone on a bare system.** Use a disposable Debian or Ubuntu
  container with `sudo` and no Git. Pipe the pinned `scripts/bootstrap.sh`
  into `bash -s wsl`. Confirm that Git is installed before the clone, the
  clone has the expected commit, and the three phases complete. To test a
  specific checkout, write `url.<url>.insteadOf` to the test user's
  `~/.gitconfig` to point the clone at a disposable mirror of that checkout.
  Copy the mirror into the container with `docker cp` and make it readable with
  `chmod -R a+rX`, because Git's object files are readable only by their
  owner on a mount. Testing the Homebrew branch requires
  a disposable Mac without Command Line Tools.
- **Piped setup with a terminal.** Replace the phase scripts with fixtures in a
  temporary `HOME`. Its `dotfiles/.git` keeps bootstrap from cloning.

  ```sh
  $v exec "$RUN" 'set -e
    fixture=$(mktemp -d)
    mkdir -p "$fixture/dotfiles/scripts" "$fixture/dotfiles/.git"
    for phase in install sync system; do
      printf "if test -t 0; then echo $phase: terminal; else echo $phase: pipe; fi\n" \
        > "$fixture/dotfiles/scripts/$phase.sh"
    done
    export BOOTSTRAP=$HOME/dotfiles/scripts/bootstrap.sh HOME=$fixture
    cat "$BOOTSTRAP" | bash -s wsl
    script -qec "cat \"$BOOTSTRAP\" | bash -s wsl" /dev/null'
  ```

  All three phases print `pipe` first, then `terminal` under `script`.
- **Saved target.** In the disposable Ubuntu run, write `TARGET=macos` to
  `.env` with a Windows line ending. Sync without a target must print
  `macos requires macOS` and exit 1. The check restores `.env` on exit.

  ```sh
  $v exec "$RUN" 'set -e
    cp .env .env.verify-backup
    trap "mv .env.verify-backup .env" EXIT
    printf "TARGET=macos\r\n" > .env
    status=0
    result=$(./scripts/sync.sh --step dotfiles 2>&1) || status=$?
    printf "%s\n" "$result"
    test "$status" = 1
    grep -F "macos requires macOS" <<< "$result"'
  ```

  Run `$v doctor "$RUN"`. Then run
  `$v exec "$RUN" 'grep -Fx TARGET=wsl .env && ./scripts/sync.sh --step dotfiles'`.
  Expect `Running sync for wsl` and exit 0.
- **Empty saved target.** In the installed Ubuntu run, use an LF fixture and
  check that both runs leave the surrounding comments in place.

  ```sh
  $v exec "$RUN" 'set -e
    cp .env .env.verify-backup
    trap "mv .env.verify-backup .env" EXIT
    printf "# TARGET=macos\nTARGET=\n# keep\n" > .env
    ./scripts/sync.sh wsl --step dotfiles
    printf "# TARGET=macos\nTARGET=wsl\n# keep\n" | diff - .env
    ./scripts/sync.sh --step dotfiles
    printf "# TARGET=macos\nTARGET=wsl\n# keep\n" | diff - .env'
  ```
- **Environment defaults:** In the installed run, add a fixture name and run
  the task twice. The installed mise configuration trusts `~/dotfiles`, so the
  task runs without `mise trust`.

  ```sh
  $v exec "$RUN" 'printf "\nGIT_USER_NAME=Verifier\n" >> .env &&
    mise run env &&
    grep -x "TARGET=wsl" .env && grep -x "GIT_USER_NAME=Verifier" .env &&
    grep -x "# NEOVIM_IMAGE=1" .env &&
    before=$(sha256sum .env) && mise run env &&
    test "$(sha256sum .env)" = "$before"'
  ```

- **Git identity:** After the environment defaults check, run the `dotfiles`
  step and read the effective identity. Expect `Verifier` and
  `Verifier@github.com`.

  ```sh
  $v exec "$RUN" './scripts/sync.sh --step dotfiles &&
    git config --global --includes --get user.name &&
    git config --global --includes --get user.email'
  ```
- **Links:**
  `$v exec "$RUN" 'readlink ~/.vimrc ~/.tmux.conf ~/.claude/skills/dotfiles-confirm-typo'`
  prints three paths under `/home/tester/dotfiles/home/`.
- **Local skills stay:**
  `$v exec "$RUN" 'mkdir -p ~/.claude/skills/local && ./scripts/sync.sh --step dotfiles && ls ~/.claude/skills'`
  lists `chrome-devtools-cli`, `dotfiles-confirm-typo` and `local`.
- **Claude Code settings:** change a repository key and add a local one. Doctor
  reports the difference, and sync resets the first and keeps the second.

  ```sh
  $v exec "$RUN" 'set -e
    settings=~/.claude/settings.json
    jq ".theme = \"dark\" | .permissions.defaultMode = \"plan\"" $settings > /tmp/settings
    cp /tmp/settings $settings
    ./scripts/doctor.sh 2>&1 | grep -F "Not merged: config/claude/settings.json"
    ./scripts/sync.sh --step dotfiles | grep -F "merged: config/claude/settings.json"
    jq -e ".theme == \"dark\" and .permissions.defaultMode == \"auto\"" $settings
    test ! -L $settings'
  ```

- **Directory in the way:**
  `$v exec "$RUN" 'rm ~/.tigrc && mkdir ~/.tigrc && ./scripts/sync.sh --step dotfiles'`
  prints `/home/tester/.tigrc is a directory` and `[exit 1]`. Then
  `$v exec "$RUN" 'rmdir ~/.tigrc && ./scripts/sync.sh --step dotfiles'`
  succeeds.
- **Linked parent:** Record the target of the checkout's skill link with
  `$v exec "$RUN" 'readlink .claude/skills/dotfiles-confirm-typo'`. Then run

  ```sh
  $v exec "$RUN" 'mv ~/.claude/skills ~/.claude/skills-backup &&
    ln -s ~/dotfiles/.claude/skills ~/.claude/skills'
  $v exec "$RUN" './scripts/sync.sh --step dotfiles'
  ```

  Expect `is a link into` and `[exit 1]` from sync. Check the checkout's link
  again and confirm it has the same target. Restore the directory and rerun
  sync.

  ```sh
  $v exec "$RUN" 'unlink ~/.claude/skills &&
    mv ~/.claude/skills-backup ~/.claude/skills &&
    ./scripts/sync.sh --step dotfiles'
  ```
- **Overwrite:**
  `$v exec "$RUN" 'rm ~/.vimrc && echo local >~/.vimrc && ./scripts/sync.sh --step dotfiles && readlink ~/.vimrc'`
  ends with the repository path.
- **Local `.bash_profile`:**
  `$v exec "$RUN" 'echo "# local" >>~/.bash_profile && ./scripts/sync.sh --step dotfiles && cat ~/.bash_profile && test ! -L ~/.bash_profile'`
  prints `source ~/.bashrc` once, then `# local`.
- **Login shell:** `$v exec "$RUN" 'getent passwd tester'` ends with
  `/bin/bash`. The image creates the user with `/bin/sh`.
- **WSL browser command.** Check that `wslu` is installed and `wslview`
  resolves on PATH.

  ```sh
  $v exec "$RUN" 'dpkg-query -s wslu | grep -Fx "Status: install ok installed" &&
    command -v wslview'
  ```
- **Mise tools:** `$v exec "$RUN" 'mise -C ~ ls --global && tmux -V'` lists
  `conda:btop`, `direnv`, `fzf`, `gh`, `glow`, `node`,
  `npm:chrome-devtools-mcp`, `ripgrep`, `tmux` and `vivid` from
  `~/.config/mise/config.toml`. Check that the installed profile supplies the
  tools in a clean login shell.

  ```sh
  $v exec "$RUN" 'env -i HOME="$HOME" TERM=xterm bash -lc "command -v btop chrome-devtools direnv fzf gh glow node rg tmux vivid"'
  ```

  Repeat with `-lic` to check an interactive login. Every path should start with
  `/home/tester/.local/share/mise/`.
- **GitHub CLI extensions:** In the installed Ubuntu run, use
  `$v exec "$RUN" 'command -v gh && ./scripts/sync.sh --step gh-extensions'`.
  The step exits 0 and prints
  `Skipping GitHub CLI extensions: gh is missing or not logged in`.
  Installing `github/gh-stack` and `github/gh-pr-artifact` requires a GitHub login in the disposable
  environment.
- **Karabiner directory:** In the disposable Ubuntu run, confirm
  `~/.config/karabiner` is absent after bootstrap. Create the directory with a
  fixture file, add `KARABINER=1` to the container's `.env`, and run the
  `dotfiles` sync step through `$v exec`. Expect a warning and the original
  fixture file. Move the fixture directory aside and rerun the step.
  `readlink ~/.config/karabiner` must point to
  `~/dotfiles/home/.config/karabiner`.
- **Phase scripts:** `$v exec "$RUN" './scripts/sync.sh'` prints
  `linked:` lines and no `apt` output.
- **Upgrade:** `$v exec "$RUN" './scripts/upgrade.sh'` runs `apt` and ends with
  `upgrade completed` and `[exit 0]`.
- **Mise sync task.** Give `~/dotfiles` a local remote that is one commit ahead,
  then sync without `mise trust`, because the installed mise configuration
  trusts `~/dotfiles`.

  ```sh
  $v exec "$RUN" 'set -e
    git clone -q --bare . ~/origin.git && git remote add origin ~/origin.git
    git fetch -q origin && git branch -q -u origin/master
    git -c user.name=V -c user.email=v@example.invalid commit -q --allow-empty -m next
    git push -q origin master && git reset -q --hard HEAD~1
    mise run sync
    test "$(git log -1 --format=%s)" = next'
  ```

  Check that mise prints no trust warning and that the output has
  `sync completed`.
- **Configured repositories.** In an installed Ubuntu run, list a test
  repository in `REPOSITORIES` and clone it to `~/repo/NAME`. Its GitHub
  origin URL points to a local bare repository through Git's
  `url.<base>.insteadOf`. Set that in the system configuration, because
  `git config --global` writes through the `~/.gitconfig` link into the
  checkout. Trust the clone's mise sync task, keep an
  uncommitted edit, and add a separate commit to the remote.

  ```sh
  $v exec "$RUN" 'set -e
    git init -q -b main ~/repo-src && cd ~/repo-src
    printf "[tasks.sync]\nrun = \"touch synced-marker\"\n" > mise.toml
    echo one > tracked.txt
    git add . && git -c user.name=V -c user.email=v@example.invalid commit -qm base
    git init -q --bare -b main ~/remote/sample.git
    git push -q ~/remote/sample.git main
    sudo git config --system url."$HOME/remote/".insteadOf https://github.com/verify/
    git clone -q https://github.com/verify/sample.git ~/repo/sample
    mise trust -q ~/repo/sample/mise.toml
    echo edit >> ~/repo/sample/tracked.txt
    git -c user.name=V -c user.email=v@example.invalid commit -q --allow-empty -m ahead
    git push -q ~/remote/sample.git main
    printf "REPOSITORIES=verify/sample\n" >> ~/dotfiles/.env'
  $v exec "$RUN" 'before=$(git -C ~/repo/sample rev-parse HEAD) &&
    GIT_ALLOW_PROTOCOL=file ./scripts/sync.sh --step repositories &&
    test "$(git -C ~/repo/sample rev-parse HEAD)" != "$before" &&
    grep -Fx edit ~/repo/sample/tracked.txt &&
    test -e ~/repo/sample/synced-marker'
  ```

  The step prints `Applied autostash.` and runs the clone's sync task. The
  checks prove that HEAD advanced, the edit remains, and the task ran.
- **Doctor script:**
  `$v exec "$RUN" 'rm ~/.vimrc && ./scripts/doctor.sh'`
  prints `Not linked: ~/.vimrc` and `[exit 1]`. A finding about uncommitted
  changes comes from an earlier recipe that edited the container's checkout.
- **Doctor fix:** after that,
  `$v exec "$RUN" './scripts/doctor.sh --fix'` prints `Fixing dotfiles`, and
  ends with `No problems found` and `[exit 0]`. Then
  `$v exec "$RUN" 'readlink ~/.vimrc'` prints the repository path.
- **Doctor and the login shell:** change the shell with
  `$v exec "$RUN" 'sudo chsh -s /bin/sh tester; ./scripts/doctor.sh --fix'`.
  It prints `The login shell is /bin/sh, not /bin/bash. Run mise run system.`
  and `[exit 1]`. Then
  `$v exec "$RUN" './scripts/system.sh && ./scripts/doctor.sh'` ends with
  `No problems found`.
- **Link to a removed file.** Removing a file from `home/` leaves its link
  dangling until the next sync, which removes it because sync recorded it.

  ```sh
  $v exec "$RUN" 'set -e
    mv home/.tigrc /tmp/tigrc
    ./scripts/doctor.sh 2>&1 | grep -F "Stale link: ~/.tigrc"
    ./scripts/sync.sh --step dotfiles | grep -Fx "  removed: .tigrc"
    test ! -L ~/.tigrc
    mv /tmp/tigrc home/.tigrc && ./scripts/sync.sh --step dotfiles'
  ```
- **Missing mise tool:** In the disposable container, move the locked fzf
  installation aside.

  ```sh
  $v exec "$RUN" 'tool_dir=$(mise -C "$HOME" where fzf) &&
    [[ "$tool_dir" == "$HOME"/.local/share/mise/installs/fzf/* ]] &&
    mv "$tool_dir" "$HOME/fzf-before-doctor"'
  ```

  Run `./scripts/doctor.sh` through `$v exec` and look for fzf under
  `Missing mise tools:`. Run `./scripts/doctor.sh --fix` the same way and
  look for `Fixing mise-tools`. Confirm that `fzf --version` matches the lockfile
  and that `mise -C ~ ls --global --missing --no-header` prints nothing. The
  first doctor exits 1 and the second exits 0.
- **Outdated my binary:** change a Go source without building it.

  ```sh
  $v exec "$RUN" 'echo "// changed" >>my/main.go && ./scripts/doctor.sh'
  $v exec "$RUN" './scripts/doctor.sh --fix'
  ```

  The first prints `Missing or outdated my binary` and `[exit 1]`. The second
  prints `Fixing my` and does not report the binary again after it. Both also
  report the uncommitted change. Restore it with
  `$v exec "$RUN" 'git restore my/main.go && ./scripts/sync.sh --step my'`.
- **Errors:** `$v exec "$RUN" './scripts/sync.sh nope'` prints
  `Invalid target` and `[exit 1]`. `--bogus` prints
  `Unknown option: --bogus` and `[exit 1]`. `--step nope` prints
  `nope is not a sync step`.
  `--step shell` on `sync.sh` prints `shell is not a sync step`. `macos` prints
  `macos requires macOS`. `sudo ./scripts/sync.sh wsl` prints
  `Run this as the user to set up, not as root or with sudo`.
- **WSL VS Code settings:** stand in for WSL interop with stubs for `cmd.exe`
  and `wslpath`. The first sync keeps the fixture and prints `Kept`. The second
  copies the settings as a regular file.

  ```sh
  $v exec "$RUN" 'set -e
    interop=$(mktemp -d) user=$(mktemp -d)/Code/User
    printf "#!/bin/sh\necho \"${user%/Code/User}\"\n" > "$interop/cmd.exe"
    printf "#!/bin/sh\necho \"\$2\"\n" > "$interop/wslpath"
    chmod +x "$interop"/* && export PATH="$interop:$PATH"
    mkdir -p "$user" && echo "{\"fixture\": true}" > "$user/settings.json"
    ./scripts/sync.sh --step vscode && grep fixture "$user/settings.json"
    rm "$user/settings.json" && ./scripts/sync.sh --step vscode
    test ! -L "$user/settings.json"
    cmp config/vscode/settings.json "$user/settings.json"'
  ```

- **macOS links:** on a Mac, `$v macos-dot "$RUN"` runs both steps into a
  scratch `HOME` and lists each link, including
  `Library/Application Support/Code/User/settings.json`.
- **VS Code before first launch on macOS.** Use a Mac with the app bundle under
  `/Applications`. From the repository root, copy the scripts and settings
  to a fresh scratch home. The `macos-dot` helper creates the settings
  directory in advance, so use this check for the first-launch path. A regular
  `settings.json` written later is kept.

  ```sh
  (
    set -e
    scratch=$(mktemp -d)
    trap 'rm -rf "$scratch"' EXIT
    mkdir -p "$scratch/dotfiles/config"
    cp -R scripts "$scratch/dotfiles/"
    cp -R config/vscode "$scratch/dotfiles/config/"
    settings="$scratch/Library/Application Support/Code/User/settings.json"
    test ! -e "$(dirname "$settings")"
    env -i HOME="$scratch" PATH=/usr/bin:/bin /bin/bash \
      "$scratch/dotfiles/scripts/sync.sh" macos --step vscode
    test "$(readlink "$settings")" = "$scratch/dotfiles/config/vscode/settings.json"
    rm "$settings"
    printf '%s\n' '{"fixture": true}' >"$settings"
    env -i HOME="$scratch" PATH=/usr/bin:/bin /bin/bash \
      "$scratch/dotfiles/scripts/sync.sh" macos --step vscode
    grep -Fx '{"fixture": true}' "$settings"
  )
  ```

- **Doctor:** `$v doctor "$RUN"` now reports `ok: dotfiles are linked`.

- **Recoverable repository cleanup.** In the Ubuntu run, clone a disposable
  local bare repository to `~/repo/app`. Set `REPOSITORIES=fixture/app` in
  the dotfiles `.env` and set the clone's Git identity. Set its `origin`
  URL to `https://github.com/fixture/app.git` and configure
  `url.file://<local-path>.insteadOf` to redirect that URL back to the
  local bare repository.
  Edit a tracked file, create an untracked file, and create an ignored
  `.env`. Give the dotfiles checkout its own local bare remote, as in the mise
  sync recipe, and set `origin/HEAD`. Stub `gh` with an exported
  Bash function that returns an empty PR list. Run
  `GIT_ALLOW_PROTOCOL=file ./scripts/clean-repositories.sh </dev/null` in the Ubuntu run.
  Confirm the clone is clean and `.env` stays in place. From the clone,
  read the changes with `git show stash@{0}:<tracked-path>` and
  `git show stash@{0}^3:<untracked-path>`.

## Gotchas

- `exec` returns the command's status, so an expected failure makes `exec` fail.
- A skill shared with other agents is a symlink in `home/.claude/skills` and is linked as a symlink.
- The piped `curl` entry point clones the default branch from GitHub. Report it
  as unverified for uncommitted or unmerged changes.
- Report any `mise run` entry point you skip as unverified. Repository sync
  needs configured GitHub repositories and an authenticated `gh`.
  `mise run clean` requires a disposable Git checkout at `~/dotfiles` and an
  authenticated `gh`, because it lists open pull requests before it deletes
  stale branches. Without a login, that step fails and the others still run. On
  macOS it can also run disk cleanup, which requires the isolation described in
  [the verification skill](../SKILL.md). The upgrade recipe covers `apt` only.
  On macOS, `mise run upgrade` runs Homebrew instead.
- The `auto-sync` launch agent runs `mise run clean` before sync. Follow
  [the isolation requirements](../SKILL.md#verify-dotfiles).
- Target selection on macOS prompts on `/dev/tty` and is not covered.
- `.env` in your checkout is ignored and never reaches the container.
