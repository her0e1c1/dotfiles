---
name: verify-dotfiles
description: Verify this dotfiles repository by driving the real installer, Bash profile, tmux, Tig, containerized Neovim, and Google Cloud commands in disposable environments, capturing transcripts as evidence. Use after changing scripts/, home/, config/, neovim/ or the launcher in gcp/, or when asked to prove that a dotfiles change works.
---

# Verify dotfiles

The surface is a terminal. A user runs `scripts/bootstrap.sh`, then works in Bash,
tmux, Tig, and Neovim with the linked files. Verification runs the installer as an
unprivileged user in a fresh Ubuntu container (the `wsl` target) and types into
the installed tmux configuration.

Never run `scripts/bootstrap.sh`, `install.sh`, `sync.sh`, `system.sh`, `upgrade.sh`,
`mise run clean` with or without `--force`, `disk-clean`, `doctor-fix`, `sync`,
`install`, `system`, `upgrade` or a macOS script against the real `$HOME`. The installer replaces
files without a backup, and the macOS steps change system settings. Run
the `auto-sync` step only on an isolated Mac with disposable Git checkouts.
Verify `mise run disk-clean` on an isolated macOS machine. Use an isolated
Docker daemon for the Docker cleanup step.
A scratch home leaves `/private/tmp` and Docker data shared with the host.

Run every command from the repository root. Set a short name once:

```sh
v=.claude/skills/verify-dotfiles/scripts/verify.sh
```

Read [features/README.md](features/README.md) and the matching feature file
before driving.

## Launch

Docker must be running.

```sh
$v launch          # container with this checkout, wsl installer already run
$v launch --fresh  # same container, installer not run yet
```

The output starts with `RUN=<id>` and `EVIDENCE=<dir>` and ends with
`ready: <id>`. Pass the id to every later command. Without `ready:`, the
instance is not usable.

Launch copies tracked and untracked files into the container, including
uncommitted edits. Ignored files such as `.env` stay out. The copy is a Git
repository with one commit on `master` and no remote, because `bootstrap.sh`
tries to clone into a `~/dotfiles` without `.git`. It does not follow later
edits, so clean up and launch again after a change.

The first launch builds the `dotfiles-verify:wsl` image from the apt list in
`scripts/targets.toml`. The download can take tens of minutes on a slow Ubuntu
mirror, so run it in the background. Later launches reuse the cached image and
take seconds. Do not edit `verify.sh` while a command is running.

On a Mac with `AUTO_SYNC=1`, the hourly clean task deletes the Docker build
cache and every image that no container uses when less than 50 GiB is free.
That includes the cached image once no run is alive, and the next launch builds
it again. It keeps named volumes, and images with the label from
`neovim/Dockerfile`, such as a run's Neovim image.

Each run has its own container, state directory and evidence directory, so runs
can go side by side.

## Doctor

```sh
$v doctor RUN
```

It checks that the container is running and belongs to the run, that the
checkout is unchanged since launch, and that the dotfiles are linked. It changes
nothing. After `launch --fresh` the link check fails until you run the installer.

## Drive

Run a command as the test user in `~/dotfiles`. The exit status is passed
through:

```sh
$v exec RUN './scripts/sync.sh wsl --step dotfiles'
```

Drive an interactive session. `term` starts tmux with the installed
`~/.tmux.conf`, and its shell is a login Bash that loads the installed
`~/.config/shell/profile`:

```sh
$v term RUN                    # once per run
$v type RUN 'type cd'          # type a line and press Enter
$v keys RUN M-t h              # press keys, tmux key names
$v wait RUN 'my go --dir --ls --git-status --' 10
$v shot RUN cd-alias           # print the screen and save it
```

Wait for an expected string before the next input. Do not rely on a fixed sleep.
Use a pattern that the typed line itself cannot match.

Ask the inner tmux server for state that the screen does not show:

```sh
$v exec RUN 'tmux list-panes -a -F "#{session_name} #{pane_id} #{pane_current_path}"'
```

`resize RUN COLS ROWS` resizes the terminal. See
[features/installer.md](features/installer.md) for `macos-dot` and
[features/neovim.md](features/neovim.md) for `nvim` and `nvim-term`, which
starts a host terminal that the same commands drive until the next `term`.
[features/google-cloud.md](features/google-cloud.md) covers `gcp`, which runs
the `gcloud`, `bq`, `kubectl` and `k9s` launchers on the host.

## Evidence

Evidence goes to `~/.cache/dotfiles-verify/evidence/RUN/`:

| File               | Content                                        |
| ------------------ | ---------------------------------------------- |
| `source.txt`       | Commit, source fingerprint and `git status`    |
| `image-build.log`  | Image build output                             |
| `commands.log`     | Every `exec` command, its output and exit      |
| `screen-LABEL.txt` | Terminal screens saved by `shot`               |
| `waits.log`        | Screens matched and saved by `wait`            |
| `macos-dot.log`    | macOS installer output and the resulting links |
| `nvim*.log`        | Neovim image build and run output              |
| `gcp.log`          | Every `gcp` command, its output and exit       |

Proof standards:

- Drive the user path: the installer, typed commands and key presses. Calling a
  shell function from `exec` does not prove that its key binding or alias works.
- Capture the screen before the action and after it.
- Confirm side effects with a second read-only view, such as `readlink`,
  `tmux list-panes` or `getent passwd tester`.
- `shot` drops colors. Read them with
  `$v exec "$RUN" 'tmux capture-pane -e -p'`.
- Record the feature ID and the entry point next to each artifact label.
- `--step` skips the other steps. A run of one step does not prove a full
  install.

What the container does not prove:

- The image preinstalls the apt packages, optional ones included, `python3`,
  `vim` and `lsof`, so a launch does not prove that a bare machine can install
  them. `MISE_ENV=ci mise run test-install` runs the installer in a bare Ubuntu
  container.
- It is Ubuntu 24.04, not WSL and not Debian.
- The macOS `auto-sync`, `brew`, `cask`, `shell`, `hostname`, `macos`,
  `macos-server` and `neovim` steps are not covered, nor is `claude-plugins`,
  which skips a machine without the `claude` command. Report them as unverified.
- `shellcheck` through `MISE_ENV=ci mise run check` is static analysis, not
  proof of behavior.

## Cleanup

```sh
$v cleanup RUN
```

It removes the run's container, host terminal, Neovim containers, image and
volumes, Google Cloud containers, network and volumes, and state directory.
It keeps the evidence directory and the cached `dotfiles-verify:wsl` image. Run
it after a failed attempt too. Never remove containers, images or volumes that
the run did not create, such as `nvim:stable`, `nvim-cache`, `nvim-state` or
`gcloud_config`.

## Helpers

[scripts/verify.sh](scripts/verify.sh) is the only helper. Run `$v` without
arguments for its command list. `DOTFILES_VERIFY_DIR` moves state and evidence
away from `~/.cache/dotfiles-verify`.
