# Shell / CLI Cheatsheet

Use this when you forget the aliases, fzf helpers, or readline bindings defined in `.profile`.

## Frequently Used

| Alias / Key | Purpose                                                          |
| ----------- | ---------------------------------------------------------------- |
| `n`         | Start containerized Neovim via `nvim_start`                      |
| `g`         | `git`                                                            |
| `d`         | `docker`                                                         |
| `dc`        | `docker compose`                                                 |
| `k`         | `kubectl`                                                        |
| `t`         | Run `tmux_new`                                                   |
| `vs`        | Open VS Code rooted at the current working directory             |
| `f`         | Search for a word under the current directory and open the match |
| `cd`        | Fuzzy-select a recent directory via `fzf_select_dir`             |
| `md`        | Fuzzy-pick a Markdown file and read it with `glow`               |
| `vim`       | Open the recent-files picker instead of launching Vim directly   |

## fzf Helpers

| Command / Key | Purpose                                                                  |
| ------------- | ------------------------------------------------------------------------ |
| `Ctrl-r`      | Fuzzy-search shell history and execute the selected command              |
| `Alt-o`       | Fuzzy-pick a recent file and open it in `$EDITOR`                        |
| `Alt-d`       | Fuzzy-pick a recent directory and `cd` into it                           |
| `Alt-s`       | Fuzzy-pick a tmux session via `tmux_new`, or create `main` if none exist |
| `Alt-w`       | Fuzzy-pick a running Docker container and open a shell inside it         |
| `Alt-g`       | Jump to the parent directory with `cdls ..`                              |
| `f <word>`    | Grep under the current directory, then open the selected result          |
| `md [word]`   | Pick a Markdown file, or one containing the word, and read it in `glow`  |
| `cd <path>`   | Still works, but routes through `cdls` and prints directory info         |

## Config-Specific

| Alias / Function                | Purpose                                                                                                                                                                                                     |
| ------------------------------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| `dev`                           | Run `devcontainer --workspace-folder . ...` via `devcontainer_wrapper`                                                                                                                                      |
| `dcr`                           | `docker compose run --remove-orphans --rm`                                                                                                                                                                  |
| `dcd`                           | `docker compose down --remove-orphans --volumes`                                                                                                                                                            |
| `dcu`                           | `docker compose up`                                                                                                                                                                                         |
| `dcw`                           | `docker compose up --remove-orphans --force-recreate --watch watch`                                                                                                                                         |
| `ka`                            | `kubectl apply -f`                                                                                                                                                                                          |
| `kk`                            | `kubectl kustomize --enable-helm ... \| kubectl apply -f -`                                                                                                                                                 |
| `me`                            | `docker compose -f docker-compose.me.yml`                                                                                                                                                                   |
| `mesh`                          | Run a shell in `docker-compose.me.yml`                                                                                                                                                                      |
| `docker_remove_volume`          | Fuzzy-select removable Docker volumes and remove the selection                                                                                                                                              |
| `git_worktree [-s] [-c] <name>` | Create `.worktrees/<name>` and a matching branch; `-s` appends a three-character random suffix; `-c` copies `.env` and `mise.local.toml` when present                                                       |
| `git_worktree_purge`            | Remove secondary Git worktrees after confirmation                                                                                                                                                           |
| `t [name]`                      | Alias for `tmux_new [name]`                                                                                                                                                                                 |
| `ti`                            | `tmuxinator`                                                                                                                                                                                                |
| `tmux_new [name]`               | With no name, pick an existing tmux session via `fzf` or create `main` if none exist; with a name, create or attach. Inside tmux it switches clients and creates new sessions detached to avoid nested tmux |
| `Alt-i`                         | Edit and execute the current shell command                                                                                                                                                                  |
| `Ctrl-x r`                      | Use Bash reverse history search                                                                                                                                                                             |

## Neovim Container Flow

| Command       | Purpose                                                               |
| ------------- | --------------------------------------------------------------------- |
| `n [args...]` | Start `nvim:stable` in Docker, mounting the current working directory |
| `nvim_end`    | Optionally remove `nvim-cache` and `nvim-local` volumes               |

## Discovery

| Command                          | Purpose                                  |
| -------------------------------- | ---------------------------------------- |
| `rg '^(alias \|bind )' .profile` | Inspect aliases and readline bindings    |
| `rg '^.*\\(\\) \\{' .profile`    | Inspect custom shell functions           |
| `bind -P \| less`                | Inspect the active readline key bindings |
| `type <alias-or-function>`       | Confirm what a shortcut resolves to      |

## Dangerous / Destructive

| Command                | Purpose                                             |
| ---------------------- | --------------------------------------------------- |
| `dcd`                  | Drops compose services and removes volumes          |
| `docker_remove_volume` | Removes selected Docker volumes that are not in use |
| `nvim_end`             | Removes Neovim Docker volumes if confirmed          |
