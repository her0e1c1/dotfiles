# Shell / CLI Cheatsheet

Aliases, functions, and readline bindings from `.config/shell/`, [my/](../../my/README.md) and `.inputrc`.

## Frequently Used

| Alias     | Purpose                                   |
| --------- | ----------------------------------------- |
| `g`       | `git`                                     |
| `cc`      | Launch Claude Code with `claude`          |
| `d`       | `docker`                                  |
| `dc`      | `docker compose`                          |
| `k`       | `kubectl`                                 |
| `m`       | `mise run`                                |
| `mi`      | `mise`                                    |
| `mk`      | `make`                                    |
| `v`       | Open a file read-only with `vi -R`        |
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

## Help of `my`

`my` lists its commands, and `my ch --help` or `my help ch` shows the actions of one. `my ch list -<Tab>`
completes flags. A flag can stand before, between or after the other words. Put `--` before a word
that starts with a hyphen, as in `my ch list -- git --oneline` or `my ch copy -- --amend`.

## Settings of `my`

[`~/.config/my/my.toml`](../../home/.config/my/my.toml) lists each setting of `my` as
`# key = default`. Uncomment a line to change it. `my doctor` reports mistakes in the file.

| Setting             | What it changes                                      |
| ------------------- | ---------------------------------------------------- |
| `directory_history` | The file that lists visited directories              |
| `file_history`      | The file that lists opened files                     |
| `go_kinds`          | The kinds of rows in `my go` and their order         |
| `highlight_color`   | The color of matching text in `list`                 |
| `ip_url`            | The service that `my ip global` asks                 |
| `ip_timeout`        | Seconds before `my ip global` gives up               |
| `port_kill_signal`  | The signal that `my port kill` sends, such as `TERM` |

## Replace text across files

`my replace FILE_PATTERN SUBSTITUTION...` shows a unified diff and asks once before saving.
Press `y` to apply the changes or Enter to leave the files alone.

```bash
my replace README.md 's/old/new/g'
my replace '*.go' 's/old/new/g' --dry-run
my replace 'src/**/*.ts' 's/oldName/newName/g' 's/OldType/NewType/g' -y
```

Quote the glob so Bash passes it as one argument. A literal path starts in the current
directory. `*.go` matches at any depth, `./*.go` only here, and `src/**/*.ts` includes files
directly in `src`. The search skips hidden paths, files ignored by ripgrep and files containing
a NUL byte. Use only trusted Perl substitutions. Even a preview runs them in order on each line.

Use `--dry-run` to preview without a prompt or `-y` (`--yes`) to apply without asking.
Flags can go before, between or after the arguments. Redirecting input or output makes the
command preview only unless you pass `-y`. Each file is checked for edits before saving.

## IP addresses

`my ip` shows the local and public IPv4 addresses. If a lookup fails, it shows the other
result, marks the missing address as unavailable and returns a nonzero status.

- `my ip local` prints the source IPv4 address selected by the OS for outbound traffic.
  It sends no packets. A VPN or WSL can affect which address you see.
- `my ip global` prints the public IPv4 address that [ipify](https://api.ipify.org) sees
  over HTTPS. The request times out after five seconds.
  Change the service with `ip_url` and the limit with `ip_timeout`.

## Environment checks

Run `my env` before switching projects or deploying. It prints five lines for the current shell.

| Row       | What it shows                                                                          |
| --------- | -------------------------------------------------------------------------------------- |
| `mise`    | Active config file paths, including paths containing spaces.                           |
| `Git`     | Worktree root and branch, or the short commit ID for a detached HEAD.                  |
| `Docker`  | Current context or a `DOCKER_HOST` override, with the host URI hidden.                 |
| `GCP`     | Selected target and project. A shell project override takes precedence.                |
| `kubectl` | Current context from the selected target's kubeconfig, or why the launcher is blocked. |

With a configured target, `kubectl config current-context` can start the Google Cloud CLI
container. It reads the context without contacting the cluster. With no target, `my env`
skips kubectl and shows a named gcloud configuration if one is selected. Unavailable tools
do not prevent the other rows from printing. Run `gcp status` for sign-in and setup checks.

Run `my doctor` from any directory to check that the profile finished loading, that the shell can
find fzf and a clipboard command, that Git has a global name and email, and that `my.toml` has no
mistakes. It then runs `mise -C ~/dotfiles run doctor` to check the installation. Either check can
cause a nonzero exit. The command accepts no arguments and makes no repairs.

## Bash history

`my ch` is short for `my command_history`. Both names support the same actions and Tab completion.

| Command                                 | Purpose                                                                           |
| --------------------------------------- | --------------------------------------------------------------------------------- |
| `my ch list [term ...]`                 | Print distinct commands containing every term, newest first.                      |
| `my ch list <term> [term ...] --delete` | Preview the matches, then press `y` to delete them, including duplicates.         |
| `my ch copy [query]`                    | Pick a command in fzf and copy it to the clipboard without running it.            |
| `my ch delete [query]`                  | Pick commands in fzf. Tab marks several, Enter shows the count, and `y` confirms. |
| `my ch clean`                           | Trim trailing spaces and tabs, then keep the newest copy of each command.         |
| `my ch edit`                            | Edit the shared file in `$EDITOR` (default `vi`).                                 |

`list` ignores case and matches each term literally, in any order. Use quotes to keep a phrase
together. In a terminal, matching text appears in bold yellow with its original spelling, including
in the `--delete` preview. `highlight_color` changes the color. Pipes and files receive plain text.
Set `NO_COLOR=1` to disable highlighting.

- `my ch list MAIN git log` matches both `git log --oneline main` and `git -C repo log main`.
- `my ch list "git log" main` matches only the first command.
- `my ch list docker build --delete` requires both terms. The confirmation counts duplicates.
  `my ch list --delete docker build` does the same.
- `my ch list -- git --delete` searches for `git` and the literal flag `--delete` without deleting anything.

Bash saves commands and their search terms under either name, including the command you just used
to delete entries. Start the line with a space to skip saving that command.

Each new interactive Bash shell cleans the shared history once. Repeats can accumulate while a shell
stays open. Use `my ch cl<Tab>` to clean them immediately. Cleanup preserves leading and internal
whitespace, including line breaks, and a final space or tab escaped with a backslash. If the file mixes
plain and timestamped entries, use `my ch edit` to review it manually.

To choose individual commands, use `my ch delete docker`. Type `my ch d<Tab>` to complete
`my ch delete`. Esc cancels the picker. Each pane refreshes `Ctrl-r` at its next prompt.

If another pane changes the file during `my ch edit`, reopen it before saving to keep the new commands.

## Jump across histories

Run `my go` to search recent destinations in one fzf picker. Start with a query such as
`my go auth` or type `[file]` in the picker to narrow the results. Esc cancels. `go_kinds` sets
which of these kinds it lists and in what order.

- `[repo]` and `[dir]` change directory. A visited Git root appears only once, as a repository.
- `[file]` opens an existing recent file in `$EDITOR` and moves it to the top of file history.
- `[branch]` lists recent local branches across the current repository’s worktrees, excluding
  the current branch. Enter switches branches or moves to the owning worktree like `my bh switch`.
  Outside a Git working tree the picker omits branches.

## Directory history

`my dh` is short for `my directory_history`. Both names support the same Tab completion and
search syntax as `my ch`. They use the paths in `~/.mydirs`, which `directory_history` can move.

- `my dh list [term ...]` shows distinct paths, most recently visited first.
- `my dh cd [query]` picks a directory in fzf and changes to it, like `cd` without a path.
- `my dh copy [query]` copies a path from fzf without changing directories.
- `my dh delete [query]` lets you select paths in fzf. `my dh list work src --delete` previews
  all paths containing both terms. Confirm with `y` to remove entries from history only.
- `my dh clean` removes duplicate paths and paths that no longer point to directories.
- `my dh edit` opens the directory list in `$EDITOR`.

Each prompt records the current directory again, even if you just removed its entry.

## Repository history

`my rh`, `my repository_history list` and `my dh list --repo` show Git working tree roots in
order of the most recent visit to any directory inside each one. A visit counts even without a
commit or edit. Linked worktrees and nested repositories each get their own entry.

- `my rh list [term ...]` searches root paths using the same rules as `my dh list`.
- `my rh cd [query]` selects a root in fzf and changes to it.
- `my rh copy [query]` copies a selected root path.

Git resolves the visited directories on demand. Missing directories and paths outside working
trees are skipped. Manage the underlying visits with `my dh`. To search directory names for
the literal text `--repo`, use `my dh list -- --repo`.

## Branch history

`my bh` is short for `my branch_history` and defaults to `list`. It reads Git’s local HEAD
reflog. Switching branches counts even without a commit. Visiting a worktree with `cd` does
not record a switch. Git can expire old entries.

- `my bh list [term ...]` shows recently checked-out local branches in this worktree, newest
  first. An asterisk marks the current branch. Deleted branches and detached commits are skipped.
- `my bh list --all [term ...]` merges switches across this repository’s worktrees by time.
  A worktree with no switches uses its oldest available reflog entry.
- `my bh copy [--all] [query]` picks a branch name in fzf and copies it without the marker.
- `my bh switch [query]` picks from all worktrees except the current branch. It changes directory
  to the owning worktree if the branch is checked out elsewhere. Otherwise it runs `git switch`.

## File history

`my fh` is short for `my file_history`. Both names support Tab completion and use
`~/.recent_files`, the same list as `vim` and `Alt-o`. `file_history` can move it.

- `my fh open [query]` picks an existing file in fzf, moves it to the top and opens it in `$EDITOR`.
- `my fh list [term ...]` shows distinct paths, newest first. Search works like `my ch list`.
- `my fh copy [query]` copies a selected path to the clipboard.
- `my fh delete [query]` selects entries in fzf. `my fh list notes --delete` previews matches.
  Confirm with `y` to remove history entries only. The files stay on disk.
- `my fh clean` removes duplicates and paths that no longer point to regular files.
- `my fh edit` opens the history list itself in `$EDITOR`.

## fzf Helpers

| Command / Key | Purpose                                                                           |
| ------------- | --------------------------------------------------------------------------------- |
| `cd [path]`   | `cdls` into the path. Without one, pick a recent directory                        |
| `vim`         | Pick a recent file and open it in `$EDITOR`, the host's `vi`                      |
| `f <word>`    | Search here with `rg` (a regex), skipping ignored files, and open the match       |
| `md [word]`   | Pick a Markdown file, optionally one containing the word, and read it in `glow`   |
| `Ctrl-t`      | Pick paths below here from the typed word and replace it. `Tab` marks several     |
| `Ctrl-r`      | Search history with the text you typed and put the selected command on the prompt |
| `Alt-o`       | Pick a recent file and open it in `$EDITOR`, the host's `vi`                      |
| `Alt-d`       | Pick a recent directory and `cd` into it                                          |
| `Alt-s`       | Run `tmux_new`                                                                    |
| `Alt-w`       | Pick a running Docker container and open a shell in it                            |
| `Alt-g`       | `cdls ..`                                                                         |

`Ctrl-r` includes short commands like `dcu` and keeps multiline commands together when
Bash records them as one entry. Inside the picker, press `Ctrl-r` again to switch between
relevance and newest first. `Alt-r` shows or hides nearby nonmatches, and `Ctrl-/` toggles
word wrap. `Enter` puts the command on the prompt for editing. `Esc` keeps your original input.

For equal scores, `Ctrl-t`, `Alt-d` and `Alt-o` prefer matches in the final path component.
Remaining ties keep the original order, newest first for directory and file history.
With an empty query, long paths show their right end. Word movement in the query follows `/`.

## Docker / Kubernetes

| Alias | Purpose                                                             |
| ----- | ------------------------------------------------------------------- |
| `dcu` | `docker compose up`                                                 |
| `dcr` | `docker compose run --remove-orphans --rm`                          |
| `dcd` | `docker compose down --remove-orphans --volumes`                    |
| `dcw` | `docker compose up --remove-orphans --force-recreate --watch watch` |
| `ka`  | `kubectl apply -f`                                                  |
| `kk`  | `kubectl kustomize --enable-helm`, then `kubectl apply` on success  |

## Google Cloud

| Command                | Purpose                                                              |
| ---------------------- | -------------------------------------------------------------------- |
| `gcp_use [name]`       | Choose the Google Cloud target for this shell. `gcp_use -` unsets it |
| `gcp [task] [args...]` | Run a task of `~/dotfiles/gcp` from any directory, or list the tasks |

In interactive Bash, `google_cloud_platform` is an alias for `gcp`.

The target chosen with `gcp_use` sets the project of `gcloud` and `bq`, the cluster of
`kubectl` and `k9s`, and the target of the `gcp/` tasks. The prompt shows
`[gcp:<name> <project>]` in yellow. A new shell starts without a target.

To [preview Cloud Storage deletions](../../gcp/README.md#delete-cloud-storage-objects-or-buckets),
use `google_cloud_platform_delete` with `gcs-object` for one object, `gcs-prefix` for a path
ending in `/`, or `gcs-bucket` for **all object versions and the bucket itself**.
All three require an explicit `--target` and ignore `gcp_use`.
Tab completes the task, `--target`, a name from `~/.config/gcp/*.env` and `gs://`.
Type the bucket name and any path yourself. After the URI, type `--e` and press Tab to complete `--execute`.
Only targets named `dev`, `stg` or `staging` allow execution.

## Git Worktree

| Command                             | Purpose                                                                    |
| ----------------------------------- | -------------------------------------------------------------------------- |
| `my worktree [-s] [-c] [--] <name>` | `cd` into `.worktrees/<name>`, creating it and a matching branch if needed |
| `-s`, `--suffix`                    | Append a random three-character suffix to the name                         |
| `-c`, `--copy-config`               | Copy `.env` and `mise.local.toml` if present                               |

Short form: `my wt`. The worktree goes under the main checkout, also from a linked worktree.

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
from `--help` after `-` or `--`. A command typed as a path, such as `./deploy.sh`, does not, because
Tab would run the script. `claude` and `chrome-devtools` also complete the subcommands that
`--help` lists under `Commands:`, as in `claude mcp add --transport`. `gcp` completes the tasks of
`~/dotfiles/gcp` and the options of a task, as in `gcp sql-backup --description`. `gcloud` asks
its container for commands, flags and flag values, as in `gcloud compute instances list --verbosity`,
but not for resource names, which need the API. `bq` completes its commands, as in `bq ls`.

Type `gh pr ` (with a trailing space), press `Shift-Tab`, then type `crte` to find `create`.
`Enter` inserts the choice for editing. `Esc` keeps the original input. A single match completes
immediately. Try `g switch ` for branches or `m ` for project tasks.

## Neovim Container Flow

| Command       | Purpose                                                          |
| ------------- | ---------------------------------------------------------------- |
| `n [args...]` | Start `nvim:stable` in Docker with the working directory mounted |
| `Ctrl-q q`    | Detach from the `n` container and leave it running               |

`n` opens only files below the working directory. For any other file, use `vim <file>`.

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
| `git_submodule_reset`               | Check out each submodule's recorded commit, discarding local changes                  |
| `git_delete_local_branches`         | List stale local branches; with `-y`, force-delete matches and their linked worktrees |
| `git_delete_remote_closed_branches` | Delete remote branches of closed PRs that no open PR uses; `-y` skips confirmation    |
| `git_worktree_purge`                | After confirmation, force-remove secondary worktrees                                  |
| `my port [list [PORT]]`             | List visible TCP listeners, optionally filtered by port. Short form: `my pt`          |
| `my pt find PORT`                   | Print the first bindable TCP port on 127.0.0.1 from PORT upward. No reservation.      |
| `my pt open PORT`                   | Open the local HTTP server on PORT in the default browser.                            |
| `my pt info PORT`                   | Show each listener’s PID, parent PID, full command and working directory.             |
| `my pt cd PORT`                     | Enter the listener’s working directory. Requires a single visible PID.                |
| `my pt pick [info\|open\|cd]`       | Select a listening port with fzf, then run the chosen action (default: info).         |
| `my port kill PORT`                 | Send SIGKILL, or `port_kill_signal`, to all visible TCP listeners on PORT (1–65535).  |
| `my replace`                        | Show the diff and ask before applying it. `-y` skips confirmation                     |
| `nvim_end`                          | After confirmation, remove the `nvim-cache` and `nvim-state` volumes                  |
| `extract`                           | Unpack into the working directory, possibly replacing existing files                  |
| `my dh clean`                       | Remove duplicates and missing directories from directory history                      |
| `gen_mermaid_svg`                   | Write generated Mermaid output in the current directory                               |
| `mac_socks5`                        | Replace a macOS network service's SOCKS proxy while connected, then restore it        |
| `ka` / `kk` / `kubectl_kustomize`   | Apply resources to the current Kubernetes context                                     |

## Discovery

| Command                                                                    | Purpose                                  |
| -------------------------------------------------------------------------- | ---------------------------------------- |
| `rg '^[[:blank:]]*(alias \|bind )' home/.config/shell/profile`             | Inspect aliases and readline bindings    |
| `rg '^[[:alnum:]_]+\(\)[[:blank:]]*\{' home/.config/shell/profile my/*.sh` | Inspect custom shell functions           |
| `bind -P \| less`                                                          | Inspect the active readline key bindings |
| `type <alias-or-function>`                                                 | Confirm what a shortcut resolves to      |
