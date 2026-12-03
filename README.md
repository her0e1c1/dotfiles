# Install

## Run install script

Run the installer as your usual user. It invokes `sudo` for system changes.
The installer saves the initial target in `~/dotfiles/.env`.

`install.sh` is a sync command, and this repository is the source of truth. The
`dotfiles` and `vscode` steps replace an existing file or symlink at a
destination without a backup. This overwrite is intended. Before you run the
installer, back up any local file that you want to keep.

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

## CI setup

Dependabot auto-merge and Auto-fix depend on GitHub repository settings. With a
`gh` login that has admin access, apply them from the checkout:

```bash
mise run ci-setup
```

## Repository layout

The repository separates what you configure (definitions) from what places it on a machine (sync).

### Definitions

Edit these to change your settings. Nothing here runs.

- `home/` mirrors `$HOME`. Add a new dotfile or agent skill by placing it at its home path, such as `home/.agents/skills/NAME/SKILL.md`. To give Claude Code the same skill, also run `ln -s ../../.agents/skills/NAME home/.claude/skills/NAME`. The sync links each skill separately, so local skills in `~/.claude/skills` stay.
- `config/` holds settings that do not live at the same path on every machine, such as `config/vscode/` and `config/keyboard/`.
- `scripts/targets.toml` selects the install steps and package lists for `macos`, `macos-server`, and `wsl`.

### Sync

These put the definitions on a machine. Do not store settings here.

- `scripts/install.sh` runs the target's steps with the concerns in `scripts/lib/`. Pass `--step NAME` (repeatable) to run only those steps.
- `mise.toml` defines every task. Run `mise tasks` to list them.

| Definition       | Sync step                   | Destination                                       |
| ---------------- | --------------------------- | ------------------------------------------------- |
| `home/`          | `dotfiles` (`mise run dot`) | Each file is symlinked to the same path under `~` |
| `config/vscode/` | `vscode`                    | The VS Code user settings directory               |

## Clone dotfiles for development

```bash
mise run github
```

This creates an HTTPS checkout at `~/repo/dotfiles`. Sign in through the browser
if GitHub CLI prompts you. The checkout reuses that login for `git pull` and
`git push`. `./scripts/install.sh` uses `~/dotfiles` for the installed configuration.

## Sync agent skills

Install pstack for Claude Code from the official
[cursor/plugins](https://github.com/cursor/plugins) marketplace. Codex has no
official build, so it uses the community
[pstack-claude](https://github.com/michael-denyer/pstack-claude) port. Run the
same command again to update. The task skips any CLI missing from your PATH.

```sh
mise run skills
```

Repository-managed skills sync with `mise run dot`.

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
