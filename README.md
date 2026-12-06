# dotfiles

## Install

> [!WARNING]
> The installer overwrites existing dotfiles without a backup. Back up the files you want to keep. It keeps an existing VS Code `settings.json` or `keybindings.json` that is not a link and reports it instead of linking.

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

After the install, log out and back in to use Bash as your login shell.

`bootstrap.sh` is for the first setup. It runs `install.sh`, `sync.sh`, and `system.sh` in `scripts/`. Later, run the task you need. The tasks use the target saved in `.env`.

## Tasks

In a checkout with [mise](https://mise.jdx.dev/), run:

| Command               | What it does                                                         | sudo    |
| --------------------- | -------------------------------------------------------------------- | ------- |
| `mise run env`        | Appends the keys `.env` lacks from `.env.example`, comments kept     | No      |
| `mise run doctor`     | Reports broken links, missing packages, plugins, clones, local edits | No      |
| `mise run doctor-fix` | Repairs the links, packages, plugins, and clones `doctor` reports    | May ask |
| `mise run clean`      | Discards `~/dotfiles` changes, repairs, deletes stale branches       | May ask |
| `mise run sync`       | Applies the checkout, then clones or pulls `REPOSITORIES`            | No      |
| `mise run update`     | Pulls the latest dotfiles into `~/dotfiles`, then syncs them         | No      |
| `mise run install`    | Adds missing packages and Claude Code plugins, without upgrades      | May ask |
| `mise run upgrade`    | Upgrades Homebrew packages, `mise.toml` tools, and plugins (macOS)   | May ask |
| `mise run disk-clean` | Deletes Go build cache, unused Docker data, 3-day idle temp (macOS)  | No      |
| `mise run system`     | Sets the login shell, hostname, and macOS server system settings     | Yes     |

`REPOSITORIES` in `~/dotfiles/.env` lists GitHub repositories as `owner/name`, separated by commas. Each one lives in `~/repo/NAME`.

```bash
REPOSITORIES=her0e1c1/dotfiles,owner/name
```

`GIT_USER_NAME` in `~/dotfiles/.env` is required. `git commit` fails while it is empty. `GIT_USER_EMAIL` is optional and defaults to `GIT_USER_NAME@github.com`. `mise run sync` writes them to `~/.config/git/identity`, which `.gitconfig` includes.

`NEOVIM_IMAGE=on` in `~/dotfiles/.env` makes `sync` (and so `update`) build the Neovim image with `mise run nvim:build`, which the `n` command runs. It needs Docker and applies to macOS targets. `doctor` reports a missing image and `doctor-fix` and `clean` build it. Leave the line commented out to keep it off.

- `sync` clones each missing repository over HTTPS with the GitHub CLI login, so run `gh auth login` first for private ones. In each clone it fast-forwards the default branch of `origin`. It never switches branches or discards changes. It reports a branch that diverged or that another worktree has checked out, and leaves alone a directory that is not a clone of that repository.
- `doctor` reports the repositories that are not cloned, and `doctor-fix` clones them. It does not check whether a clone is up to date.
- `clean` runs `git_delete_local_branches -y` in each clone. This force-deletes local branches without commits for a week and without an open pull request, and removes their worktrees, including uncommitted changes. See what would go with `git_delete_local_branches` in that repository.

`upgrade` records the new tool versions in `mise.lock`. Commit that change. A weekly workflow also opens a pull request that bumps both lockfiles.

The weekly workflow skips releases younger than seven days. To lock a younger release you have checked, run the `mise.lock` workflow by hand with `force` on (Actions, then Run workflow). It bumps every tool without the age limit and leaves the pull request unmerged, so read its diff before you merge it.

`sync` also installs the CLI tools in `home/.config/mise/config.toml` at the versions locked in `home/.config/mise/mise.lock`. `upgrade` does not touch them. To bump them before the weekly pull request, run this in a development checkout and commit the change:

```bash
MISE_CONFIG_DIR="$PWD/home/.config/mise" mise lock --global --bump
```

The Bash prompt shows a red notice with the `update` command while `~/dotfiles` is behind `origin/master`. It fetches in the background at most once an hour.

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

`mise run github` clones a development checkout to `~/repo/dotfiles`. In the checkout, install [mise](https://mise.jdx.dev/) and run `mise install` once. `mise tasks` lists all tasks.

```bash
mise run check # Check with Biome, StyLua, shfmt, and ShellCheck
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
