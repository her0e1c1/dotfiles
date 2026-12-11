# Shell / CLI Cheatsheet

Aliases, fzf helpers, and readline bindings from `.profile`.

## Frequently Used

| Alias   | Purpose                                              |
| ------- | ---------------------------------------------------- |
| `g`     | `git`                                                |
| `d`     | `docker`                                             |
| `dc`    | `docker compose`                                     |
| `k`     | `kubectl`                                            |
| `vs`    | Open VS Code rooted at the current working directory |
| `m`     | `mise run`                                           |
| `mi`    | `mise`                                               |
| `mk`    | `make`                                               |
| `ll`    | `ls -alF`                                            |
| `ls`    | `ls -aCF`                                            |
| `sl`    | Alias for `ls`                                       |
| `l`     | Alias for `ls`                                       |
| `r`     | Restore terminal settings with `stty sane`           |
| `codex` | Run Codex with the terra profile                     |

## Utilities

| Command             | Purpose                                                                                       |
| ------------------- | --------------------------------------------------------------------------------------------- |
| `urlencode`         | Encode a string for use in a URL                                                              |
| `urldecode`         | Decode a URL-encoded string                                                                   |
| `timestamp`         | Convert a Unix timestamp to a UTC date and time                                               |
| `jsonload`          | Parse JSON from standard input and print the Python value                                     |
| `copy`              | Copy standard input to the platform clipboard (macOS or WSL)                                  |
| `extract <archive>` | Extract an archive; for standalone gzip/bzip2, write the decompressed data to standard output |

## fzf Helpers

| Command / Key | Purpose                                                                  |
| ------------- | ------------------------------------------------------------------------ |
| `cd [path]`   | No path: pick a recent directory. A path: `cdls` into it                 |
| `vim`         | Pick a recent file instead of launching Vim directly                     |
| `f <word>`    | Grep under the current directory, then open the selected match           |
| `md [word]`   | Pick a Markdown file, optionally containing the word, and read in `glow` |
| `Ctrl-r`      | Fuzzy-search shell history and execute the selected command              |
| `Alt-o`       | Fuzzy-pick a recent file and open it in `$EDITOR`                        |
| `Alt-d`       | Fuzzy-pick a recent directory and `cd` into it                           |
| `Alt-s`       | Fuzzy-pick a tmux session via `tmux_new`, or create `main` if none exist |
| `Alt-w`       | Fuzzy-pick a running Docker container and open a shell inside it         |
| `Alt-g`       | Jump to the parent directory with `cdls ..`                              |

## Docker / Kubernetes

| Alias                  | Purpose                                                             |
| ---------------------- | ------------------------------------------------------------------- |
| `dcu`                  | `docker compose up`                                                 |
| `dcr`                  | `docker compose run --remove-orphans --rm`                          |
| `dcd`                  | `docker compose down --remove-orphans --volumes` (removes volumes)  |
| `dcw`                  | `docker compose up --remove-orphans --force-recreate --watch watch` |
| `me`                   | Run the nearest `Makefile.me` in the current or parent directory    |
| `mesh`                 | Run a shell in `docker-compose.me.yml`                              |
| `docker_remove_volume` | Fuzzy-select unused Docker volumes and remove the selection         |
| `ka`                   | `kubectl apply -f`                                                  |
| `kk`                   | `kubectl kustomize --enable-helm ... \| kubectl apply -f -`         |

## Git Worktree

| Command                         | Purpose                                                                        |
| ------------------------------- | ------------------------------------------------------------------------------ |
| `git_worktree [-s] [-c] <name>` | Create `.worktrees/<name>` and a matching branch, or `cd` into it if it exists |
| `-s`                            | Append a three-character random suffix to the name                             |
| `-c`                            | Copy `.env` and `mise.local.toml` when present                                 |
| `git_worktree_purge`            | Remove secondary Git worktrees after confirmation                              |

## tmux

| Command           | Purpose                                                           |
| ----------------- | ----------------------------------------------------------------- |
| `t [name]`        | Alias for `tmux_new [name]`                                       |
| `tmux_new`        | No name: pick a session via `fzf`, or create `main` if none exist |
| `tmux_new <name>` | Create or attach to `<name>`                                      |
| `ti`              | `tmuxinator`                                                      |

Inside tmux, `tmux_new` switches clients and creates new sessions detached to avoid nested tmux.

## Readline

| Key        | Purpose                                    |
| ---------- | ------------------------------------------ |
| `Alt-i`    | Edit and execute the current shell command |
| `Ctrl-x r` | Use Bash reverse history search            |

## Neovim Container Flow

| Command       | Purpose                                                               |
| ------------- | --------------------------------------------------------------------- |
| `n [args...]` | Start `nvim:stable` in Docker, mounting the current working directory |
| `nvim_end`    | Remove the `nvim-cache` and `nvim-state` volumes after confirmation   |

## Dangerous / Destructive

Review the target and any pending changes before using these commands. Commands that operate on the current Docker context or Kubernetes context can affect more than the current directory.

| Command                             | Effect                                                                                |
| ----------------------------------- | ------------------------------------------------------------------------------------- |
| `dcd`                               | Stop the current Compose project and remove its volumes and orphan containers         |
| `docker_purge`                      | After confirmation, prune unused containers, volumes, Docker objects, and images      |
| `docker_remove_containers_safe`     | Prune stopped containers without confirmation                                         |
| `docker_compose_down`               | Stop all listed Compose projects and remove their volumes                             |
| `docker_remove_containers`          | Force-remove all containers in the current Docker context                             |
| `docker_remove_networks`            | Remove custom networks in the current Docker context                                  |
| `docker_remove_volumes`             | Remove all Docker volumes that can be removed                                         |
| `docker_remove_volume`              | Remove selected unused Docker volumes                                                 |
| `docker_remove_all`                 | Remove containers, custom networks, and volumes                                       |
| `docker_remove_images`              | Attempt to remove dangling images                                                     |
| `traefik_end`                       | Remove the Traefik container and network                                              |
| `git_submodule_update`              | Update checked-out submodules to their remote revisions                               |
| `git_submodule_reset`               | Hard-reset the repository's submodule worktrees, discarding local changes             |
| `git_delete_local_branches`         | List stale local branches; with `-y`, force-delete matches and their linked worktrees |
| `git_delete_remote_closed_branches` | Delete the matching remote branches of closed PRs; `-y` skips confirmation            |
| `git_worktree_purge`                | After confirmation, force-remove secondary worktrees                                  |
| `port_kill`                         | Force-stop processes matching a TCP port                                              |
| `replace`                           | Preview matching content; with `-y`, modify the matching file in place                |
| `nvim_end`                          | After confirmation, remove Neovim's cache and state volumes                           |
| `extract`                           | Extract archives into the working directory, potentially replacing existing files     |
| `update_mydirs` / `update_files`    | Rewrite directory/file history, including the supplied file for `update_files`        |
| `gen_mermaid_svg`                   | Write generated Mermaid output in the current directory                               |
| `mac_socks5`                        | Change the named macOS network service's SOCKS proxy while connected                  |
| `ka` / `kk` / `kubectl_kustomize`   | Apply resources to the current Kubernetes context                                     |

## Discovery

| Command                          | Purpose                                  |
| -------------------------------- | ---------------------------------------- |
| `rg '^(alias \|bind )' .profile` | Inspect aliases and readline bindings    |
| `rg '^.*\\(\\) \\{' .profile`    | Inspect custom shell functions           |
| `bind -P \| less`                | Inspect the active readline key bindings |
| `type <alias-or-function>`       | Confirm what a shortcut resolves to      |
