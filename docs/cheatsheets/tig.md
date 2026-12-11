# tig Cheatsheet

Custom bindings from this repo's `.tigrc`.

## Frequently Used

| Key | Context                             | Purpose                                               |
| --- | ----------------------------------- | ----------------------------------------------------- |
| `c` | `refs`                              | Checkout the selected branch                          |
| `c` | `main`                              | Checkout the selected commit                          |
| `b` | `main` / `refs`                     | Create and checkout a branch from the selected commit |
| `C` | `generic`, `status`, `main`, `refs` | Run `git commit -v`                                   |
| `p` | `refs`                              | Push the selected branch with upstream                |
| `r` | `refs`                              | Pull with `--ff-only --rebase`                        |
| `F` | `refs`                              | Fetch and prune the selected remote                   |
| `H` | `generic`                           | Open `tig` history for the selected file              |
| `w` | `diff`                              | Toggle line wrapping in diffs (`wrap-lines`)          |
| `W` | `generic`                           | Toggle whitespace ignoring in diffs (`ignore-space`)  |

## Push and Merge

| Key      | Context         | Purpose                               |
| -------- | --------------- | ------------------------------------- |
| `<Esc>P` | `generic`       | Push current HEAD with upstream       |
| `<Esc>P` | `refs`          | Force-push selected branch with lease |
| `M`      | `main` / `refs` | Merge the selected commit             |
| `;mm`    | `refs`          | Merge the selected commit             |
| `;mo`    | `refs`          | Merge with `-X ours`                  |
| `;mt`    | `refs`          | Merge with `-X theirs`                |
| `;ma`    | `generic`       | Abort merge                           |
| `;mc`    | `generic`       | Continue merge                        |

## Rebase and Pick

| Key   | Context   | Purpose                                                      |
| ----- | --------- | ------------------------------------------------------------ |
| `I`   | `main`    | Start autosquash interactive rebase from the selected commit |
| `I`   | `refs`    | Confirm and rebase onto the selected branch                  |
| `R`   | `refs`    | Rebase onto the selected branch                              |
| `O`   | `main`    | Rebase current HEAD onto a prompted base                     |
| `;ra` | `generic` | Abort rebase                                                 |
| `;rc` | `generic` | Continue rebase                                              |
| `;rs` | `generic` | Skip rebase                                                  |
| `K`   | `main`    | Cherry-pick the selected commit                              |
| `R`   | `main`    | Revert the selected commit without committing                |

## gh / Diff Helpers

| Key   | Context                 | Purpose                                                     |
| ----- | ----------------------- | ----------------------------------------------------------- |
| `;gg` | `generic`               | Open GitHub in the browser                                  |
| `;gc` | `generic`               | Create a PR with `gh pr create --fill --web --assignee @me` |
| `;gv` | `generic`               | View the current PR in the browser                          |
| `;gl` | `generic`               | List PRs                                                    |
| `v`   | `blame`, `main`, `tree` | Browse the selected file or commit on GitHub                |
| `;gb` | multiple                | Browse the selected file, commit, or branch on GitHub       |
| `;dd` | `generic`               | Diff `commit..HEAD` in tig                                  |
| `;dr` | `generic`               | Diff `HEAD..commit` in tig                                  |
| `;d3` | `generic`               | Diff `commit...HEAD` in tig                                 |
| `;df` | `generic`               | Diff a prompted hash against the selected file              |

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
| `rg '^bind' .tigrc`          | Inspect custom bindings in this repo                  |
| `tig` then move across views | Confirm which view a binding applies to               |
| `less .tigrc`                | Inspect view-specific commands and shell integrations |

## Dangerous / Destructive

| Key             | Context  | Purpose                                                           |
| --------------- | -------- | ----------------------------------------------------------------- |
| `dd`            | `refs`   | Delete the selected local branch                                  |
| `dr`            | `refs`   | Delete the selected remote branch                                 |
| `dw`            | `refs`   | Force-remove the selected branch's worktree and delete its branch |
| `dt`            | `refs`   | Delete the selected tag                                           |
| `dd`            | `stash`  | Drop the selected stash                                           |
| `dc`            | `status` | Run `git clean -d -f`                                             |
| `R`             | `status` | Run `git reset --hard HEAD`                                       |
| `S`             | `main`   | Soft reset to the selected commit                                 |
| `R` / `H` / `S` | `reflog` | Reset, hard reset, or soft reset to the selected commit           |
