# What `mise run clean` deletes and saves

`mise run clean` prepares `~/dotfiles` and your clones for the next `mise run sync`, and frees disk space on macOS. It asks nothing, so read this page before you run it or set `AUTO_SYNC`.

> [!WARNING]
> A stale branch goes together with its linked worktree. Uncommitted changes and untracked files in that worktree are deleted, not stashed.

## Two modes

| Command                  | Disk cleanup on macOS              | Use it                          |
| ------------------------ | ---------------------------------- | ------------------------------- |
| `mise run clean`         | Only when less than 50 GiB is free | Unattended, as `AUTO_SYNC` does |
| `mise run clean --force` | Always                             | When you want the space now     |

Everything except the disk cleanup is the same in both modes. `--force` does not delete anything that this page lists as kept. `mise run disk-clean` runs the disk cleanup alone, and always cleans.

## What each run does

1. It stashes the changes in `~/dotfiles`. If the stash fails, the run stops there.
2. It runs `doctor.sh --fix`, as `mise run doctor-fix` does.
3. It deletes the stale branches of `~/dotfiles`. Then it stashes the changes and deletes the stale branches in each clone that `REPOSITORIES` in `~/dotfiles/.env` lists.
4. It cleans the disk.

A failure in steps 2 to 4 does not stop the steps after it. The run then exits with a nonzero status.

## Changes in your checkouts

- **Main checkouts.** Changes to tracked files and untracked files of `~/dotfiles` and of each clone in `~/repo` go to the stash of that repository. Ignored files such as `.env` stay in place.
- **Linked worktrees.** Their changes are never stashed. They stay as they are until the worktree is stale.
- **Stale branches.** A branch is stale when its last commit and its last reflog entry are both at least a week old and it has no open pull request. Creating a branch adds a reflog entry, so a new branch stays for a week. The branch and its linked worktree are deleted. A worktree without a branch is deleted by the same two dates. The branch that the main checkout is on and the default branch of `origin` stay.
- **Unfinished operations.** While a merge, cherry-pick, revert, or rebase is in progress in a main checkout, the run prints its path and the operation, and neither stashes there nor deletes branches of that repository. An unfinished operation in a linked worktree does not protect that worktree.

## Get a stash back

Go to the repository and list the stashes. Each run that found changes added one named `mise run clean`.

```bash
cd ~/repo/NAME
git stash list
```

Look at the changes and the untracked files before you restore them.

```bash
git stash show --include-untracked --patch 'stash@{0}'
```

Restore them. If they conflict with newer commits, Git keeps the stash.

```bash
git stash pop 'stash@{0}'
```

To read one file without restoring anything, use `git show 'stash@{0}:PATH'` for a tracked file and `git show 'stash@{0}^3:PATH'` for an untracked file.

## Disk cleanup

The disk cleanup runs only on macOS.

| Deleted                                                                                        | Kept                                                         |
| ---------------------------------------------------------------------------------------------- | ------------------------------------------------------------ |
| The Go build cache                                                                             |                                                              |
| `~/.cache/uv`                                                                                  | The whole cache while a uv process uses it                   |
| Your files in `/private/tmp`, Claude Code session files, and worktrees in `~/.codex/worktrees` | Entries that changed in the last three days or hold a socket |
| Stopped containers, unused networks, and the Docker build cache                                | Running containers and their networks                        |
| Docker images that no container uses, including those of `gcloud` and `k9s`                    | `nvim:stable`                                                |
| Anonymous Docker volumes that no container uses                                                | Every named volume                                           |

Named volumes hold data that a stopped project still needs, such as a database, the Neovim undo history, and the Google Cloud sign-in. They therefore no longer shrink on their own. List the unused volumes, and remove one that you no longer need. This deletes its data.

```bash
docker volume ls --filter dangling=true
docker volume rm NAME
```

## Stop the hourly run and read its log

`AUTO_SYNC` in `~/dotfiles/.env` runs `mise run clean`, then `mise run sync`, every hour. Each run replaces the log of the one before.

```bash
less ~/Library/Logs/dotfiles-auto-sync.log
```

A run that fails also copies its log to `~/Library/Logs/dotfiles-auto-sync.failed.log`. `mise run doctor` reports that file until a later run succeeds and deletes it.

To stop it, delete the `AUTO_SYNC` line or comment it out, then remove the launchd agent:

```bash
~/dotfiles/scripts/sync.sh --step auto-sync
```

The command prints `removed: the hourly auto-sync agent`.
