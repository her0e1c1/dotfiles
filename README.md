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

Then approve the iCloud restrictions profile in a graphical session.

### WSL (Ubuntu or Debian)

```bash
curl -fsSL https://raw.githubusercontent.com/her0e1c1/dotfiles/master/scripts/bootstrap.sh | bash -s wsl
```

Log out and back in to make Bash your login shell.

## Use

`mise tasks` lists the tasks, and [`.env.example`](.env.example) documents the settings in `~/dotfiles/.env`. See also the [command cheatsheets](docs/cheatsheets/README.md).
