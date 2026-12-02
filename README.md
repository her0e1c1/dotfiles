# Install

## Run install script

Run the installer as your usual user. It invokes `sudo` for system changes.
The installer saves the initial target in `~/dotfiles/.env`.

### macOS

```bash
curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/install-macos.sh | bash
```

### macOS Server

```bash
curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/install-macos-server.sh | bash
```

Run this in a graphical session and approve the iCloud restrictions profile in
System Settings.

### WSL (Ubuntu or Debian)

```bash
curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/install-wsl.sh | bash
```

## Run the installer

```bash
TARGET=macos-server ./scripts/install.sh
```

Run `mise run install` or `./scripts/install.sh` without a target to be asked
on macOS. WSL is chosen automatically. The installer creates `.env` in the
current checkout with the chosen `TARGET`, and later runs reuse it. Pass
`TARGET=macos`, `macos-server`, or `wsl` to skip the prompt.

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
- `scripts/install.sh` parses options and runs the concerns in `scripts/lib/`.
- `mise.toml` defines every task. Run `mise tasks` to list them.

## Clone dotfiles for development

```bash
mise run github
```

This creates an HTTPS checkout at `~/repo/dotfiles`. Sign in through the browser
if GitHub CLI prompts you. The checkout reuses that login for `git pull` and
`git push`. `./scripts/install.sh` uses `~/dotfiles` for the installed configuration.

## Sync agent skills

With Node.js 22.20 or later and `npx` available, run:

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

## Setup VSCODE

Sign in with github account by selecting `Backup and Sync Settings`

## Setup Guides

- [macOS setup](docs/setup/macos/README.md)

## Cheatsheets

- [Command cheatsheets](docs/cheatsheets/README.md)
