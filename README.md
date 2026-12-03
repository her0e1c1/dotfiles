# dotfiles

## Install

> [!WARNING]
> The installer overwrites existing dotfiles and VS Code settings without a backup. Back up the files you want to keep.

Run one of these commands as your usual user. The installer uses `sudo` for system changes.

```bash
# macOS
curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/install.sh | bash -s macos

# macOS server
curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/install.sh | bash -s macos-server

# WSL (Ubuntu or Debian)
curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/install.sh | bash -s wsl
```

For a macOS server, use a graphical session and approve the [iCloud restrictions profile](docs/setup/macos/README.md#server-icloud-settings).

After the install, log out and back in to use Bash as your login shell.

To run the installer again, run `./scripts/install.sh` in `~/dotfiles`. It uses the target saved in `.env`. It installs missing Homebrew casks and doesn't upgrade installed ones. `mise run update` upgrades them.

## Layout

- `home/` mirrors `$HOME`. `mise run dot` symlinks each file to the same path under `~`.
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
mise run check  # Check with Biome, StyLua, shfmt, and ShellCheck
mise run fix    # Apply fixes
mise run update # Upgrade Homebrew packages and the tools in mise.toml (macOS)
```

`mise run update` records the new tool versions in `mise.lock`. Commit that change.

## Supply chain

- npm, mise, and Dependabot skip releases younger than 7 days. Versions already in a lockfile still install.
- GitHub Actions are pinned to commit SHAs. `mise run ci-setup` makes GitHub reject unpinned ones.
- Homebrew packages, the Neovim image, and some container images still take the latest version.

To take a newer npm release at once, such as a security fix, run `NPM_CONFIG_MIN_RELEASE_AGE=0 npm install`. For mise, set `MISE_MINIMUM_RELEASE_AGE=0s`.

## Docs

- [macOS setup](docs/setup/macos/README.md)
- [Command cheatsheets](docs/cheatsheets/README.md)
