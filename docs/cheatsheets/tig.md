# tig Cheatsheet

Custom bindings from this repo's `.tigrc`.

## Frequently Used

| Key | Context                             | Purpose                                              |
| --- | ----------------------------------- | ---------------------------------------------------- |
| `c` | `refs`                              | Checkout the selected branch                         |
| `c` | `main`                              | Checkout the selected commit                         |
| `C` | `generic`, `status`, `main`, `refs` | Run `git commit -v`                                  |
| `p` | `refs`                              | Push the selected branch with upstream               |
| `H` | `generic`                           | Open `tig` history for the selected file             |
| `w` | `diff`                              | Toggle line wrapping in diffs (`wrap-lines`)         |
| `W` | `generic`                           | Toggle whitespace ignoring in diffs (`ignore-space`) |

## Push and Merge

| Key      | Context         | Purpose                         |
| -------- | --------------- | ------------------------------- |
| `<Esc>P` | `generic`       | Push current HEAD with upstream |
| `M`      | `main` / `refs` | Merge the selected commit       |
| `;mm`    | `refs`          | Merge the selected commit       |
| `;mo`    | `refs`          | Merge with `-X ours`            |
| `;mt`    | `refs`          | Merge with `-X theirs`          |
| `;ma`    | `generic`       | Abort merge                     |
| `;mc`    | `generic`       | Continue merge                  |

## Rebase and Pick

| Key   | Context   | Purpose                                       |
| ----- | --------- | --------------------------------------------- |
| `;ra` | `generic` | Abort rebase                                  |
| `;rc` | `generic` | Continue rebase                               |
| `K`   | `main`    | Cherry-pick the selected commit               |
| `R`   | `main`    | Revert the selected commit without committing |

## gh / Diff Helpers

| Key   | Context                                          | Purpose                                                     |
| ----- | ------------------------------------------------ | ----------------------------------------------------------- |
| `;gg` | `generic`                                        | Open GitHub in the browser                                  |
| `;gc` | `generic`                                        | Create a PR with `gh pr create --fill --web --assignee @me` |
| `;gv` | `generic`                                        | View the current PR in the browser                          |
| `;gl` | `generic`                                        | List PRs                                                    |
| `v`   | `blame`, `main`, `tree`                          | Browse the selected file or commit on GitHub                |
| `;gb` | `main`, `refs`, `blob`, `diff`, `tree`, `status` | Browse the selected file, commit, or branch on GitHub       |
| `;dd` | `generic`                                        | Diff `commit..HEAD` in tig                                  |
| `;dr` | `generic`                                        | Diff `HEAD..commit` in tig                                  |
| `;d3` | `generic`                                        | Diff `commit...HEAD` in tig                                 |
| `;df` | `generic`                                        | Diff a prompted hash against the selected file              |

## Navigation and Other Helpers

| Key                     | Context                        | Purpose                                                      |
| ----------------------- | ------------------------------ | ------------------------------------------------------------ |
| `<Ctrl-f>` / `<Ctrl-b>` | `generic`                      | Page down / up                                               |
| `g` / `G`               | `generic` (`G` also in `main`) | First / last line                                            |
| `d`                     | `generic`                      | Disabled                                                     |
| `n`                     | `tree`                         | Create a file by prompted name                               |
| `UU` / `UF`             | `refs`                         | Add an upstream remote / fetch upstream                      |
| `;si`                   | `generic`                      | Initialize and update submodules                             |
| `e`                     | `generic`                      | Edit the selected file with vi                               |
| `e`                     | `main`                         | Pick a tracked file using peco and edit it with vi           |
| `f`                     | `generic`                      | Pick a tracked file using peco and open blame                |
| `E`                     | `generic`                      | Open grep view                                               |
| `<Ctrl-g>`              | `generic`                      | Refresh                                                      |
| `;var`                  | `generic`                      | Print selected remote, repository, file and directory values |
| `<Esc>C`                | `generic`                      | Copy selected commit hash to clipboard (macOS / WSL)         |
| `;vs`                   | `generic`                      | Open selected file in VS Code                                |
| `<Esc>d` / `.`          | `generic`                      | Reopen tig in a selected directory / current directory       |

## Stash

| Key | Context   | Purpose                                                 |
| --- | --------- | ------------------------------------------------------- |
| `Y` | `generic` | Stash local changes                                     |
| `Y` | `status`  | Stash changes to the selected file with a prompted name |
| `y` | `stash`   | Apply the selected stash without removing it            |

## File and Directory Selection

| Key      | Context   | Purpose                                                |
| -------- | --------- | ------------------------------------------------------ |
| `e`      | `main`    | Select a tracked file with fzf and edit it             |
| `f`      | `generic` | Select a tracked file with fzf and open blame          |
| `<Esc>d` | `generic` | Select a tracked directory with fzf and open tig there |

Cancel a selection to return without opening anything.

## Discovery

| Command                      | Purpose                                               |
| ---------------------------- | ----------------------------------------------------- |
| `rg '^bind' home/.tigrc`     | Inspect custom bindings in this repo                  |
| `tig` then move across views | Confirm which view a binding applies to               |
| `less home/.tigrc`           | Inspect view-specific commands and shell integrations |

## Dangerous / Destructive

Bindings marked **Confirm** prompt before running. Other bindings skip tig's confirmation on purpose; a Git command may still refuse the operation.

| Key             | Context                  | Purpose                                                                |
| --------------- | ------------------------ | ---------------------------------------------------------------------- |
| `b`             | `main`, `refs`, `reflog` | Create or reset and checkout a named branch at the selected commit     |
| `B`             | `refs`                   | Reset and checkout the selected branch at the selected commit          |
| `F`             | `main`                   | Fetch and prune the remote, then reset and checkout its default branch |
| `F`             | `refs`                   | Fetch and prune the selected remote                                    |
| `dp`            | `refs`                   | Fetch remotes and prune obsolete remote-tracking refs                  |
| `<Esc>P`        | `refs`                   | **Confirm:** force-push selected branch with lease                     |
| `+`             | `generic`                | Amend the last commit, allowing an empty commit                        |
| `dd`            | `refs`                   | Force-delete the selected local branch                                 |
| `dr`            | `refs`                   | **Confirm:** delete the selected remote branch                         |
| `dw`            | `refs`                   | Force-remove the selected branch's worktree and delete its branch      |
| `dt`            | `refs`                   | Delete the selected tag                                                |
| `dd`            | `stash`                  | Drop the selected stash                                                |
| `Y`             | `stash`                  | **Confirm:** apply and remove the selected stash on success            |
| `dd`            | `status`, `blame`        | Delete the selected file from the working tree                         |
| `dd`            | `tree`                   | Delete and stage removal of the selected file                          |
| `c`             | `blame`                  | Restore the selected file from the selected commit                     |
| `c`             | `tree`                   | Restore the selected file from a prompted commit                       |
| `dc`            | `status`                 | **Confirm:** run `git clean -d -f`                                     |
| `R`             | `status`                 | **Confirm:** run `git reset --hard HEAD`                               |
| `S`             | `main`                   | **Confirm:** soft reset to the selected commit                         |
| `R` / `H` / `S` | `reflog`                 | **Confirm:** reset, hard reset, or soft reset to the selected commit   |
| `r`             | `refs`                   | Pull with `--ff-only --rebase` into the selected branch                |
| `I`             | `main`                   | Start autosquash interactive rebase from before the selected commit    |
| `I` / `R`       | `refs`                   | **Confirm:** rebase onto the selected branch                           |
| `O`             | `main`                   | Rebase current HEAD onto a prompted base                               |
| `;sa`           | `generic`                | Run `git reset --merge`                                                |
| `;rs`           | `generic`                | Skip the current rebase commit                                         |
