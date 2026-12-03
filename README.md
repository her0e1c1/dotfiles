# Install

## Run install script

Run the installer as your usual user. It invokes `sudo` for system changes.
The installer saves the initial target in `~/dotfiles/.env`.

### macOS

```bash
curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/install.sh | bash -s macos
```

### macOS Server

```bash
curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/install.sh | bash -s macos-server
```

Run this in a graphical session and approve the iCloud restrictions profile in
System Settings.

### WSL (Ubuntu or Debian)

```bash
curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/install.sh | bash -s wsl
```

## Run the installer

```bash
./scripts/install.sh macos-server
```

Pass `macos`, `macos-server`, or `wsl` as an argument to skip target selection.
Without an argument or a saved target, the installer asks on macOS and chooses
WSL automatically on other systems. It creates `.env` with the chosen target
when the file is missing.

```bash
mise run install
```

Subsequent runs use the saved target. An explicit target applies to that run.
Edit `.env` to change the saved target.

For `macos-server`, use a graphical session and approve the iCloud restrictions
profile in System Settings.

If mise is installed, `mise run install` runs the same setup.

The installer sets Bash as your login shell. On macOS it installs or upgrades
Bash with Homebrew. Log out and back in to use the new login shell.

## Repository layout

- `home/` mirrors `$HOME`. The installer symlinks every file under it to the
  same path in your home directory, so add a new dotfile by placing it there.
- `scripts/targets.toml` defines each target's install steps and its package
  lists. Edit it to change what `macos`, `macos-server`, or `wsl` installs.
- `scripts/install.sh` runs the target's steps with the concerns in
  `scripts/lib/`. Pass `--step NAME` (repeatable) to run only those steps.
- `mise.toml` defines every task. Run `mise tasks` to list them.

## Clone dotfiles for development

```bash
mise run github
```

This creates an HTTPS checkout at `~/repo/dotfiles`. Sign in through the browser
if GitHub CLI prompts you. The checkout reuses that login for `git pull` and
`git push`. `./scripts/install.sh` uses `~/dotfiles` for the installed configuration.

## Sync agent skills

Link `myskills/` into `~/.agents/skills` and `~/.claude/skills` and install the
pstack Claude Code plugin:

```sh
mise run skills
```

## Check formatting and shell scripts

Install [mise](https://mise.jdx.dev/) and run `mise install` in the repository root.

```sh
mise run check  # Check Biome formatting and run ShellCheck on tracked .sh files
mise run fix    # Format with Biome and apply available ShellCheck fixes
```

Biome checks Markdown, YAML, JSON, TypeScript, and other supported formats.
ShellCheck reports any findings that still need manual fixes.

## Test the installer

CI runs the same script. It needs Docker.

```sh
mise run test-install  # Run the wsl installer in a bare Ubuntu container
```

## Setup VSCODE

Sign in with github account by selecting `Backup and Sync Settings`

## Setup Guides

- [macOS setup](docs/setup/macos/README.md)

## Cheatsheets

- [Command cheatsheets](docs/cheatsheets/README.md)
