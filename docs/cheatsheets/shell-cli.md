# Shell / CLI Cheatsheet

Aliases, fzf helpers, and readline bindings from `.profile`.

## Frequently Used

| Alias | Purpose                                              |
| ----- | ---------------------------------------------------- |
| `g`   | `git`                                                |
| `d`   | `docker`                                             |
| `dc`  | `docker compose`                                     |
| `k`   | `kubectl`                                            |
| `vs`  | Open VS Code rooted at the current working directory |

## Archives

| Command             | Purpose                                                                                                  |
| ------------------- | -------------------------------------------------------------------------------------------------------- |
| `extract <archive>` | Unpack an archive. Standalone gzip and bzip2 files are expanded next to the original, which is retained. |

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
| `me`                   | `docker compose -f docker-compose.me.yml`                           |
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

## Discovery

| Command                          | Purpose                                  |
| -------------------------------- | ---------------------------------------- |
| `rg '^(alias \|bind )' .profile` | Inspect aliases and readline bindings    |
| `rg '^.*\\(\\) \\{' .profile`    | Inspect custom shell functions           |
| `bind -P \| less`                | Inspect the active readline key bindings |
| `type <alias-or-function>`       | Confirm what a shortcut resolves to      |
