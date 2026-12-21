# Shell / CLI Cheatsheet

Aliases, functions, and readline bindings from `.config/shell/` and `.inputrc`.

## Frequently Used

| Alias     | Purpose                                   |
| --------- | ----------------------------------------- |
| `g`       | `git`                                     |
| `d`       | `docker`                                  |
| `dc`      | `docker compose`                          |
| `k`       | `kubectl`                                 |
| `m`       | `mise run`                                |
| `mi`      | `mise`                                    |
| `mk`      | `make`                                    |
| `ll`      | GNU `ls -alF` with Tokyo Night colors     |
| `ls`      | GNU `ls -aCF` with Tokyo Night colors     |
| `sl`, `l` | `ls`                                      |
| `r`       | `stty sane`, to restore a broken terminal |

## Utilities

| Command             | Purpose                                                                                         |
| ------------------- | ----------------------------------------------------------------------------------------------- |
| `urlencode`         | URL-encode a string                                                                             |
| `urldecode`         | Decode a URL-encoded string                                                                     |
| `timestamp`         | Convert a Unix timestamp to UTC                                                                 |
| `copy`              | Copy standard input to the clipboard (macOS or WSL)                                             |
| `extract <archive>` | Unpack an archive. A standalone gzip or bzip2 file expands next to the original, which is kept. |

## fzf Helpers

| Command / Key | Purpose                                                                           |
| ------------- | --------------------------------------------------------------------------------- |
| `cd [path]`   | `cdls` into the path. Without one, pick a recent directory                        |
| `vim`         | Pick a recent file to open in Vim                                                 |
| `f <word>`    | Grep the current directory and open the selected match                            |
| `md [word]`   | Pick a Markdown file, optionally one containing the word, and read it in `glow`   |
| `Ctrl-t`      | Insert files and directories below here at the cursor. `Tab` marks several        |
| `Ctrl-r`      | Search history from the typed text, recent first, and put the match on the prompt |
| `Alt-o`       | Pick a recent file and open it in `$EDITOR`                                       |
| `Alt-d`       | Pick a recent directory and `cd` into it                                          |
| `Alt-s`       | Run `tmux_new`                                                                    |
| `Alt-w`       | Pick a running Docker container and open a shell in it                            |
| `Alt-g`       | `cdls ..`                                                                         |

## Docker / Kubernetes

| Alias | Purpose                                                             |
| ----- | ------------------------------------------------------------------- |
| `dcu` | `docker compose up`                                                 |
| `dcr` | `docker compose run --remove-orphans --rm`                          |
| `dcd` | `docker compose down --remove-orphans --volumes`                    |
| `dcw` | `docker compose up --remove-orphans --force-recreate --watch watch` |
| `ka`  | `kubectl apply -f`                                                  |
| `kk`  | `kubectl kustomize --enable-helm ... \| kubectl apply -f -`         |

## Git Worktree

| Command                         | Purpose                                                                    |
| ------------------------------- | -------------------------------------------------------------------------- |
| `git_worktree [-s] [-c] <name>` | `cd` into `.worktrees/<name>`, creating it and a matching branch if needed |
| `-s`                            | Append a random three-character suffix to the name                         |
| `-c`                            | Copy `.env` and `mise.local.toml` if present                               |

## tmux

| Command                       | Purpose                                                 |
| ----------------------------- | ------------------------------------------------------- |
| `t <name>`, `tmux_new <name>` | Create or attach to `<name>`                            |
| `t`, `tmux_new`               | Pick a session with fzf, or create `main` if none exist |

Inside tmux, `t` and `tmux_new` switch the client instead of nesting tmux.

## Readline

| Key           | Purpose                                                    |
| ------------- | ---------------------------------------------------------- |
| `Tab`         | Complete the common prefix, then cycle through choices     |
| `Shift-Tab`   | Filter multiple CLI completion candidates with fzf         |
| `Alt-i`       | Edit the current command in an editor, then run it         |
| `Ctrl-x r`    | Search history with Bash instead of fzf                    |
| `Up` / `Down` | Previous / next history entry starting with the typed text |

Both keys use the CLI's own completions for `git`, `gh`, `mise`, `docker`, `kubectl`, and `npm`,
including aliases like `g`, `m`, `dc`, and `k`. When the CLI offers no option, as in
`npm install --sa`, the options come from `npm install --help`. File completion ignores case, treats
`-` and `_` as the same, and colors candidates by file type. Other commands complete long options
from `--help` after `-` or `--`. `claude` and `chrome-devtools` also complete the subcommands that
`--help` lists under `Commands:`, as in `claude mcp add --transport`.

Type `gh pr ` (with a trailing space), press `Shift-Tab`, then type `crte` to find `create`.
`Enter` inserts the choice for editing. `Esc` keeps the original input. A single match completes
immediately. Try `g switch ` for branches or `m ` for project tasks.

## ble.sh

`~/.bashrc` loads [ble.sh](https://github.com/akinomyoga/ble.sh) in interactive shells. It colors
the command line as you type, with file names in the `ls` colors, and suggests the rest of the line
in gray from history and completions.

| Key                      | Purpose                                                                   |
| ------------------------ | ------------------------------------------------------------------------- |
| `Right`, `Ctrl-f`, `End` | At the end of the line, accept the gray suggestion                        |
| `Alt-f`, `Alt-Right`     | Accept the next word of the suggestion                                    |
| `Enter`                  | Run the line. On an unfinished line, such as an open quote, add a newline |
| `Ctrl-j`                 | Run a line that spans several lines                                       |

`Up`, `Down`, and `Ctrl-x r` show the search in a status line, and `Enter` runs the match as before.
`Shift-Tab` shows ble.sh's completion menu instead of the fzf filter.

## Neovim Container Flow

| Command       | Purpose                                                          |
| ------------- | ---------------------------------------------------------------- |
| `n [args...]` | Start `nvim:stable` in Docker with the working directory mounted |
| `Ctrl-q q`    | Detach from the `n` container and leave it running               |

## Dangerous / Destructive

Check the target and any pending changes first. Docker and Kubernetes commands act on the current context, which can reach beyond the current directory.

| Command                             | Effect                                                                                |
| ----------------------------------- | ------------------------------------------------------------------------------------- |
| `dcd`                               | Stop the current Compose project and remove its volumes and orphan containers         |
| `docker_purge`                      | After confirmation, prune unused containers, volumes, Docker objects, and images      |
| `docker_remove_containers_safe`     | Prune stopped containers without confirmation                                         |
| `docker_compose_down`               | Stop all listed Compose projects and remove their volumes                             |
| `docker_remove_containers`          | Force-remove all containers in the current Docker context                             |
| `docker_remove_networks`            | Remove custom networks in the current Docker context                                  |
| `docker_remove_volumes`             | Remove all Docker volumes that can be removed                                         |
| `docker_remove_volume`              | Pick unused Docker volumes and remove them                                            |
| `docker_remove_all`                 | Remove containers, custom networks, and volumes                                       |
| `docker_remove_images`              | Attempt to remove dangling images                                                     |
| `traefik_end`                       | Remove the Traefik container and network                                              |
| `git_submodule_update`              | Update checked-out submodules to their remote revisions                               |
| `git_submodule_reset`               | Hard-reset the repository's submodule worktrees, discarding local changes             |
| `git_delete_local_branches`         | List stale local branches; with `-y`, force-delete matches and their linked worktrees |
| `git_delete_remote_closed_branches` | Delete the matching remote branches of closed PRs; `-y` skips confirmation            |
| `git_worktree_purge`                | After confirmation, force-remove secondary worktrees                                  |
| `port_kill`                         | Force-stop processes matching a TCP port                                              |
| `replace`                           | Show a diff for each matching non-ignored file; with `-y`, apply it in place          |
| `nvim_end`                          | After confirmation, remove the `nvim-cache` and `nvim-state` volumes                  |
| `extract`                           | Unpack into the working directory, possibly replacing existing files                  |
| `update_mydirs` / `update_files`    | Rewrite the directory / file history, including the file passed to `update_files`     |
| `gen_mermaid_svg`                   | Write generated Mermaid output in the current directory                               |
| `mac_socks5`                        | Change the named macOS network service's SOCKS proxy while connected                  |
| `ka` / `kk` / `kubectl_kustomize`   | Apply resources to the current Kubernetes context                                     |

## Discovery

| Command                                                            | Purpose                                  |
| ------------------------------------------------------------------ | ---------------------------------------- |
| `rg '^[[:blank:]]*(alias \|bind )' home/.config/shell/profile`     | Inspect aliases and readline bindings    |
| `rg '^[[:alnum:]_]+\(\)[[:blank:]]*\{' home/.config/shell/profile` | Inspect custom shell functions           |
| `bind -P \| less`                                                  | Inspect the active readline key bindings |
| `type <alias-or-function>`                                         | Confirm what a shortcut resolves to      |
