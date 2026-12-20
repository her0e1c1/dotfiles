# btop Cheatsheet

btop's default keys. This repo has no btop config.

## Frequently Used

| Key              | Purpose                                          |
| ---------------- | ------------------------------------------------ |
| `q` / `Ctrl-c`   | Quit                                             |
| `F1` / `?` / `h` | Show help and all keys                           |
| `Esc` / `m`      | Toggle the main menu                             |
| `F2` / `o`       | Show options                                     |
| `f` / `/`        | Filter processes; start with `!` for a regex     |
| `Delete`         | Clear the filter                                 |
| `Left` / `Right` | Select the previous / next sort column           |
| `r`              | Reverse the sort order                           |
| `e`              | Toggle tree view                                 |
| `u`              | Pause the process list                           |
| `+` / `-`        | Lengthen / shorten the update interval by 100 ms |
| `Ctrl-r`         | Reload the config file from disk                 |
| `Ctrl-z`         | Suspend btop                                     |

## Boxes and Presets

| Key                         | Purpose                                     |
| --------------------------- | ------------------------------------------- |
| `1` / `2` / `3` / `4` / `5` | Toggle the CPU / MEM / NET / PROC / GPU box |
| `p` / `Shift-p`             | Cycle view presets forwards / backwards     |

## Process List

| Key                | Purpose                                             |
| ------------------ | --------------------------------------------------- |
| `Up` / `Down`      | Select a process                                    |
| `PgUp` / `PgDn`    | Jump one page                                       |
| `Home` / `End`     | Jump to the first / last page                       |
| `Space`, `+` / `-` | Expand / collapse the selected process in tree view |
| `C`                | Expand / collapse the selected process's children   |
| `E`                | Collapse / expand all processes in tree view        |
| `c`                | Toggle per-core CPU usage                           |
| `%`                | Toggle the memory display mode                      |

## Selected Process

| Key     | Purpose                        |
| ------- | ------------------------------ |
| `Enter` | Show details                   |
| `F`     | Follow the process             |
| `t`     | Terminate with SIGTERM (15)    |
| `k`     | Kill with SIGKILL (9)          |
| `s`     | Pick or enter a signal to send |
| `N`     | Set a new nice value           |

## Memory, Disks, and Network

| Key       | Purpose                                             |
| --------- | --------------------------------------------------- |
| `d`       | Toggle the disks view in the MEM box                |
| `i`       | Toggle disk I/O mode with big graphs                |
| `b` / `n` | Select the previous / next network device           |
| `z`       | Toggle totals reset for the current device          |
| `a` / `y` | Toggle auto / synced scaling for the network graphs |
