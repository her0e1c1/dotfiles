# dotfiles

## Install

> [!WARNING]
> The installer overwrites existing dotfiles without a backup. Back up the files you want to keep. An existing VS Code `settings.json` that is not a link is kept and reported. VS Code keybindings are not managed by dotfiles.

Run one of these commands as your usual user. The installer uses `sudo` for system changes.

<!-- Keep each target in its own code block so GitHub's copy button copies only the command for that target. -->

### macOS

```bash
curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/bootstrap.sh | bash -s macos
```

### macOS server

```bash
curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/bootstrap.sh | bash -s macos-server
```

For a macOS server, use a graphical session and approve the [iCloud restrictions profile](docs/setup/macos/README.md#server-icloud-settings).

### WSL (Ubuntu or Debian)

```bash
curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/bootstrap.sh | bash -s wsl
```

### After installation

Log out and back in to make Bash your login shell.

`bootstrap.sh` is for the first setup. It runs `install.sh`, `sync.sh`, and `system.sh` in `scripts/`. After that, run the task you need. Tasks use the target saved in `.env`.

## Tasks

In a checkout with [mise](https://mise.jdx.dev/), run:

| Command               | What it does                                                         | sudo    |
| --------------------- | -------------------------------------------------------------------- | ------- |
| `mise run env`        | Appends the keys `.env` lacks from `.env.example`, comments kept     | No      |
| `mise run doctor`     | Reports broken links, missing packages, plugins, clones, local edits | No      |
| `mise run doctor-fix` | Repairs the links, packages, plugins, and clones `doctor` reports    | May ask |
| `mise run clean`      | Discards changes, repairs, prunes branches, then runs `disk-clean`   | May ask |
| `mise run sync`       | Pulls and applies `~/dotfiles`, then syncs `REPOSITORIES`            | No      |
| `mise run install`    | Adds missing packages and Claude Code plugins, without upgrades      | May ask |
| `mise run upgrade`    | Upgrades Homebrew, Claude Code plugins, gh extensions (macOS)        | Yes     |
| `mise run disk-clean` | Deletes Go/uv caches, unused Docker, 3-day idle temp/Codex worktrees | No      |
| `mise run system`     | Sets the login shell, hostname, and macOS server system settings     | Yes     |

`REPOSITORIES` in `~/dotfiles/.env` lists GitHub repositories as `owner/name`, separated by commas. Each one lives in `~/repo/NAME`.

```bash
REPOSITORIES=her0e1c1/dotfiles,owner/name
```

`GIT_USER_NAME` in `~/dotfiles/.env` is required. `git commit` fails while it is empty. `GIT_USER_EMAIL` is optional and defaults to `GIT_USER_NAME@github.com`. `mise run sync` writes them to `~/.config/git/identity`, which `.gitconfig` includes.

On macOS targets, `NEOVIM_IMAGE=on` in `~/dotfiles/.env` makes `sync` build the Docker image that `n` runs, with `mise run nvim:build`. `doctor` reports a missing image, and `doctor-fix` and `clean` build it.

On macOS targets, `AUTO_SYNC=on` in `~/dotfiles/.env` makes `sync` install a launchd agent that runs `mise run clean`, then `mise run sync`, once an hour. `clean` comes first because tools rewrite files in `~/dotfiles` and the clones, which would stop the fast-forward pulls. Each run discards uncommitted changes as `clean` does, and the first run comes an hour after `sync`. Any other value makes `sync` remove the agent. `doctor` reports an agent that is missing, stale, or left behind. The last run logs to `~/Library/Logs/dotfiles-auto-sync.log`.

`KARABINER=on` in `~/dotfiles/.env` makes `install` add the Karabiner-Elements cask and `sync` link `~/.config/karabiner` to the repository for Karabiner-Elements. Move an existing `~/.config/karabiner` directory away first, because `sync` keeps it and only warns.

- `sync` clones missing repositories over HTTPS with the GitHub CLI login, so run `gh auth login` first for private ones. It fast-forwards each clone's default branch from `origin`, and never switches branches or discards changes. It stashes uncommitted changes to tracked files in a checked-out default branch before the pull and pops them after. When the pop conflicts, the changes stay in `git stash list`. It leaves untracked files alone, so when `origin` adds a file at the path of an untracked local file, the pull stops and `sync` reports that clone as failed. Then it runs the clone's own `mise run sync` when the clone has that task, except in a clone of this repository. It reports a diverged branch or one checked out in another worktree, and skips a directory that is not a clone of that repository.
- `doctor` reports repositories that are not cloned, and `doctor-fix` clones them. Neither checks whether a clone is up to date.
- `clean` runs `git_delete_local_branches -y` in `~/dotfiles`, then discards tracked and untracked changes in each clone's main checkout, keeping ignored files, and runs `git_delete_local_branches -y` there. It force-deletes local branches with no commits for a week and no open pull request, and removes their worktrees. It also removes linked worktrees with no branch (detached HEAD) whose commit is a week old. A linked worktree with staged, unstaged, or untracked changes stays, with its branch, and the output lists it as kept with the reason. Run `git_delete_local_branches` in a repository to see what would go. Last, `clean` runs `disk-clean`.

A weekly workflow opens a pull request that bumps the lockfiles, skipping releases younger than seven days. To lock a younger release you have checked, run the `mise.lock` workflow by hand with `force` on. That run installs the newest mise and bumps every tool without the age limit, and it does not merge automatically, so read its diff before you merge it.

`sync` also installs the CLI tools in `home/.config/mise/config.toml` at the versions locked in `home/.config/mise/mise.lock`. `upgrade` does not touch them. To bump them before the weekly pull request, run this in a development checkout and commit the change:

```bash
MISE_CONFIG_DIR="$PWD/home/.config/mise" mise lock --global --bump
```

`minimum_release_age = "7d"` in `home/.config/mise/config.toml` keeps `mise lock --bump` and the weekly pull request from picking a release younger than seven days. A release is therefore locked on the first run after its seventh day. glow needs 3.1.0 or later (published 2026-12-01, lockable from 2026-12-08), because 3.0.0 and earlier blank the page when the tmux pane is resized. Until the lock holds 3.1.0, `md` shows that blank page. To lock a release earlier, run the command above with `--minimum-release-age 0d` after checking the release yourself, and say so in the pull request.

The Bash prompt shows a red notice with the `sync` command while `~/dotfiles` is behind `origin/master`. It fetches in the background at most once an hour.

## Layout

- `home/` mirrors `$HOME`. `mise run sync` symlinks each file to the same path under `~`.
- `~/.bash_profile` stays local to each machine, so lines that tools such as Docker Desktop append there stay out of Git. The installer only adds `source ~/.bashrc` to it.
- `config/` holds settings whose path differs between machines.
- `scripts/` holds the installer. `scripts/targets.toml` selects the steps and packages for each target.

To add an agent skill, create `home/.agents/skills/NAME/SKILL.md`. To share it with Claude Code, also run this command:

```bash
ln -s ../../.agents/skills/NAME home/.claude/skills/NAME
```

## Development

`mise run github` clones a development checkout to `~/repo/dotfiles`. `mise tasks` lists all tasks.

The check tools and the `check` and `fix` tasks live in `mise.ci.toml`, which mise loads only with `MISE_ENV=ci`, so no machine installs them unless you ask. CI runs `check` on every pull request, and the Auto-fix workflow pushes the fixes. To run them in the checkout:

```bash
export MISE_ENV=ci
mise install
mise run check # Check code, GitHub Actions, mise tasks, Markdown links, and npm release age
mise run fix   # Apply fixes
```

## Supply chain

- npm, mise, and Dependabot skip releases younger than 7 days. Versions already in a lockfile still install.
- uv also skips releases younger than 7 days. It counts a `uv.lock` made without this cooldown as outdated, so `uv sync` relocks it and `uv sync --locked` fails.
- npm runs no install scripts. Packages that build at install, such as native modules, break, and `npm run` also skips `pre` and `post` scripts.
- Dependabot and the weekly `mise.lock` pull requests merge automatically once the required checks pass.
- Homebrew verifies that its own CI built each formula bottle. This needs `gh auth login`, and casks are not covered.
- GitHub Actions are pinned to commit SHAs. `mise run ci-setup` makes GitHub reject unpinned ones.
- The Neovim image pins Neovim by checksum, and the LazyVim starter and plugins by commit. `make -C neovim update` moves Neovim to the newest release at least 7 days old, and the starter and plugins to their newest commits.
- Homebrew packages, Claude Code plugins, apt packages in the Neovim image, and some container images still take the latest version.

To take a newer npm release at once, such as a security fix, run `NPM_CONFIG_MIN_RELEASE_AGE=0 npm install`. For mise, set `MISE_MINIMUM_RELEASE_AGE=0s`. For uv, set `UV_EXCLUDE_NEWER="0 days"`.

To run the install scripts of one package you trust, run `NPM_CONFIG_IGNORE_SCRIPTS=false npm rebuild <package>`.

## Docs

- [macOS setup](docs/setup/macos/README.md)
- [Command cheatsheets](docs/cheatsheets/README.md)
