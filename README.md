# dotfiles

## Install

> [!WARNING]
> The installer overwrites existing dotfiles without a backup.

Run one command as your usual user. The installer uses `sudo` for system changes.

<!-- Keep each target in its own code block so GitHub's copy button copies only the command for that target. -->

### macOS

```bash
curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/bootstrap.sh | bash -s macos
```

### macOS server

```bash
curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/bootstrap.sh | bash -s macos-server
```

Then approve the [iCloud restrictions profile](docs/setup/macos/README.md#server-icloud-settings) in a graphical session.

### WSL (Ubuntu or Debian)

```bash
curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/bootstrap.sh | bash -s wsl
```

Log out and back in to make Bash your login shell.

## Settings

`~/dotfiles/.env` holds the target and options. [`.env.example`](.env.example) documents each key.

## Tasks

| Command               | What it does                                                                 |
| --------------------- | ---------------------------------------------------------------------------- |
| `mise run env`        | Adds the keys `.env` lacks from `.env.example`                               |
| `mise run doctor`     | Reports broken links, missing packages, plugins, and clones                  |
| `mise run doctor-fix` | Repairs what `doctor` reports                                                |
| `mise run sync`       | Pulls `~/dotfiles`, links `home/`, adds Claude plugins                       |
| `mise run install`    | Adds missing packages                                                        |
| `mise run upgrade`    | Upgrades Homebrew, Claude Code plugins, and gh extensions                    |
| `mise run clean`      | Stashes local changes, deletes stale branches, frees disk                    |
| `mise run system`     | Sets the login shell, hostname, and macOS server settings                    |
| `mise run ci-setup`   | Applies the [GitHub repository settings](docs/setup/github.md) (needs admin) |

`mise tasks` lists every task.

## Layout

- `home/` mirrors `$HOME`. `sync` links each file to the same path under `~`.
- `config/` holds settings that `sync` does not link: per-machine paths, and Claude Code settings that it merges into `~/.claude/settings.json`.
- `scripts/` holds the installer. `scripts/targets.toml` lists the steps and packages per target.

## Development

```bash
export MISE_ENV=ci
mise install
mise run check
mise run fix
```

CI runs `check` on every pull request.

## Docs

- [macOS setup](docs/setup/macos/README.md)
- [GitHub repository settings](docs/setup/github.md)
- [Command cheatsheets](docs/cheatsheets/README.md)
