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

## Run make install

```bash
make install TARGET=macos-server
```

Choose `macos`, `macos-server`, or `wsl`. The installer creates `.env` in the
current checkout when it is missing. You can also copy `.env.example` to `.env`
and fill in `TARGET` before running `make install`.

```bash
make install
```

Subsequent runs use the saved target. An explicit target applies to that run.
Edit `.env` to change the saved target.

For `macos-server`, use a graphical session and approve the iCloud restrictions
profile in System Settings.

If mise is installed, `mise run install` runs the same setup.

The installer sets Bash as your login shell. On macOS it installs or upgrades
Bash with Homebrew. Log out and back in to use the new login shell.

## Clone dotfiles for development

```bash
make github
```

This creates an HTTPS checkout at `~/repo/dotfiles`. Sign in through the browser
if GitHub CLI prompts you. The checkout reuses that login for `git pull` and
`git push`. `make install` uses `~/dotfiles` for the installed configuration.

## Sync agent skills

With Node.js 22.20 or later and `npx` available, run:

```sh
make skills
```

Edit `skills.txt` to add or remove sources, then rerun `make skills`. Use one
`owner/repo` per line for all skills in a repository, or `owner/repo@skill-name`
for a single skill. Use a GitHub directory URL to select a plugin's skills.
The default list syncs Cursor's pstack skills. Keep your own skills in
`myskills/`, with one directory per skill. An empty `skills.txt` syncs only
the local skills.

`make skills` (also `make skill`) rebuilds `.agents/skills/` with downloaded
skills and links to `myskills/`. It links that directory to `~/.agents/skills`
and `~/.claude/skills`. Run it from the checkout you want to use for those
links, such as `~/dotfiles`. If either home path exists as a regular file or
directory, the command stops and reports the path.

## Check formatting and shell scripts

Install [mise](https://mise.jdx.dev/) and run `mise install` in the repository root.

```sh
make check  # Check Biome formatting and run ShellCheck on tracked .sh files
make fix    # Format with Biome and apply available ShellCheck fixes
```

Biome checks Markdown, YAML, JSON, TypeScript, and other supported formats.
ShellCheck reports any findings that still need manual fixes.

## Setup VSCODE

Sign in with github account by selecting `Backup and Sync Settings`

## Setup Guides

- [macOS setup](docs/setup/macos/README.md)

## Cheatsheets

- [Command cheatsheets](docs/cheatsheets/README.md)
