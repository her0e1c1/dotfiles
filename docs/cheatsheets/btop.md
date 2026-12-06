# btop Cheatsheet

btop's default keys; this repo has no btop config. Press `?` in btop for the full list.

## Frequently Used

| Key              | Purpose                                         |
| ---------------- | ----------------------------------------------- |
| `q` / `Ctrl-c`   | Quit                                            |
| `F1` / `?` / `h` | Show help                                       |
| `Esc` / `m`      | Toggle the main menu                            |
| `F2` / `o`       | Show options                                    |
| `f` / `/`        | Filter processes; start with `!` for a regex    |
| `Delete`         | Clear the filter                                |
| `Left` / `Right` | Select the previous/next sort column            |
| `r`              | Reverse the sort order                          |
| `e`              | Toggle tree view                                |
| `u`              | Pause the process list                          |
| `+` / `-`        | Add/subtract 100 ms to/from the update interval |
| `Ctrl-r`         | Reload the config file from disk                |
| `Ctrl-z`         | Suspend btop to the background                  |

## Boxes and Presets

| Key       | Purpose                      |
| --------- | ---------------------------- |
| `1`       | Toggle the CPU box           |
| `2`       | Toggle the MEM box           |
| `3`       | Toggle the NET box           |
| `4`       | Toggle the PROC box          |
| `5`       | Toggle the GPU box           |
| `p`       | Cycle view presets forwards  |
| `Shift-p` | Cycle view presets backwards |

## Process List

| Key                  | Purpose                                           |
| -------------------- | ------------------------------------------------- |
| `Up` / `Down`        | Select a process                                  |
| `PgUp` / `PgDn`      | Jump one page                                     |
| `Home` / `End`       | Jump to the first/last page                       |
| `Space`              | Expand/collapse the selected process in tree view |
| `+` / `-` (selected) | Expand/collapse the selected process in tree view |
| `C`                  | Expand/collapse the selected process's children   |
| `E`                  | Collapse/expand all processes in tree view        |
| `c`                  | Toggle per-core CPU usage of processes            |
| `%`                  | Toggle the memory display mode                    |

## Selected Process

| Key     | Purpose                               |
| ------- | ------------------------------------- |
| `Enter` | Show details for the selected process |
| `F`     | Follow the selected process           |
| `t`     | Terminate with SIGTERM (15)           |
| `k`     | Kill with SIGKILL (9)                 |
| `s`     | Pick or enter a signal to send        |
| `N`     | Set a new nice value                  |

## Memory, Disks, and Network

| Key       | Purpose                                      |
| --------- | -------------------------------------------- |
| `d`       | Toggle the disks view in the MEM box         |
| `i`       | Toggle disk I/O mode with big graphs         |
| `b` / `n` | Select the previous/next network device      |
| `z`       | Toggle totals reset for the current device   |
| `a`       | Toggle auto scaling for the network graphs   |
| `y`       | Toggle synced scaling for the network graphs |
