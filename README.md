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

| Command                  | What it does                                                                                                                         |
| ------------------------ | ------------------------------------------------------------------------------------------------------------------------------------ |
| `mise run env`           | Adds the keys `.env` lacks from `.env.example`                                                                                       |
| `mise run doctor`        | Reports broken links, missing packages, plugins, and clones                                                                          |
| `mise run doctor-fix`    | Repairs what `doctor` reports, except `system` settings                                                                              |
| `mise run sync`          | Pulls `~/dotfiles`, links `home/`, adds Claude plugins                                                                               |
| `mise run install`       | Adds missing packages                                                                                                                |
| `mise run upgrade`       | Updates installed packages, plugins, and gh extensions                                                                               |
| `mise run clean`         | Stashes changes in main checkouts, deletes stale branches and their worktrees with uncommitted changes, frees disk when space is low |
| `mise run clean --force` | Does the same, including the old worktrees, and always frees disk                                                                    |
| `mise run system`        | Sets the login shell, hostname, and macOS server settings                                                                            |

`mise tasks` lists every task.

## Layout

- `home/` mirrors `$HOME`. `sync` links each file to the same path under `~`.
- `config/` holds settings that `sync` does not link: per-machine paths, and Claude Code settings that it merges into `~/.claude/settings.json`.
- `scripts/` holds the installer. `scripts/targets.toml` lists the steps and packages per target.
- `test/<feature>/` groups [Bats](https://bats-core.readthedocs.io/) tests by feature. `mise run test` covers all groups except `test/installer/` (`mise run test-install`) and `test/gcp/` (`mise run test-gcp` from `gcp/`), which need Docker.
- [gcp/](gcp/README.md) runs `gcloud`, `bq`, `kubectl`, `k9s` and Google Cloud operations in Docker.
- [my/](my/README.md) provides the `my` Go command, Bash integration and Tab completion.
- [neovim/](neovim/README.md) configures the editor that `nvim` runs in Docker.

## Development

```bash
export MISE_ENV=ci
mise install
mise run check
mise run test
mise run fix
```

CI runs `check` on every pull request.

## Docs

- [What `mise run clean` deletes and saves](docs/clean.md)
- [macOS setup](docs/setup/macos/README.md)
- [Command cheatsheets](docs/cheatsheets/README.md)
