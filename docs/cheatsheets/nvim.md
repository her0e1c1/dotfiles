# Neovim Cheatsheet

Use this when you know the edit flow but forget the command name or this config's custom keymaps.

## Frequently Used

| Key            | Purpose                   |
| -------------- | ------------------------- |
| `<leader>/`    | grep across the project   |
| `<leader>z`    | zen mode                  |
| `<leader>uw`   | toggle line wrap          |
| `:e`           | Reload the current buffer |
| `:checkhealth` | Run health checks         |

## Find Files

| Key               | Purpose                                               |
| ----------------- | ----------------------------------------------------- |
| `<leader><space>` | Open files from the project root (`<leader>fF` remap) |
| `<leader>ff`      | Find files from the current working directory         |
| `<leader>fF`      | Open files from the project root                      |
| `<leader>fr`      | Open recent files (`<leader>r` remap)                 |
| `<leader>fc`      | Find Neovim config files                              |
| `<leader>:`       | Command history                                       |

## Find Directories

| Key         | Purpose                                                             |
| ----------- | ------------------------------------------------------------------- |
| `<leader>E` | Open Snacks explorer at the buffer's directory (`p` goes to parent) |
| `<leader>o` | Open the current buffer's directory in netrw                        |
| `<leader>d` | Pick subdirectories (max depth 1) under the current directory       |
| `<leader>D` | Pick recursive subdirectories under the project root                |
| `<leader>l` | Show `ls -1`-style entries for the current buffer's directory       |
| `<leader>O` | Pick from netrw directory history                                   |

## Buffers

| Key                       | Purpose                                |
| ------------------------- | -------------------------------------- |
| `H` / `L`                 | Go to previous / next buffer           |
| `<leader>fb`, `<leader>L` | Pick a buffer (`<leader>L` is a remap) |
| `<leader>bd`              | Delete the buffer                      |

## Netrw

Open netrw with `o` from the dashboard or `:e .` from anywhere.

| Key       | Purpose                                          |
| --------- | ------------------------------------------------ |
| `<Enter>` | Open file or enter directory                     |
| `-`       | Go to parent directory                           |
| `%`, `a`  | Create a new file (`a` is a remap of `%`)        |
| `d`       | Create a new directory                           |
| `R`       | Rename file or directory                         |
| `D`       | Delete file or directory                         |
| `b`       | Open buffer picker (`<leader>fb` remap)          |
| `f`       | Open project root files (`<leader>fF` remap)     |
| `r`       | Open recent files (`<leader>fr` remap)           |
| `o`       | Open netrw directory history (`<leader>O` remap) |
| `l`       | Show directory entries picker                    |
| `?`       | Show local netrw keymaps                         |
| `g?`      | Open `:help netrw-browse-maps`                   |

## Vim Basics

| Key     | Purpose                                                                 |
| ------- | ----------------------------------------------------------------------- |
| `:w`    | Save the current buffer                                                 |
| `:q`    | Quit the current window                                                 |
| `:qa`   | Quit all windows                                                        |
| `<C-q>` | Enter Visual Block mode; useful on Windows where `<C-v>` is often paste |

## Command Line

| Key     | Purpose        |
| ------- | -------------- |
| `<C-w>` | Clear line     |
| `<C-q>` | Selection mode |

## Discovery

| Key / Command                  | Purpose                   |
| ------------------------------ | ------------------------- |
| `<leader>f?`                   | Search available keymaps  |
| `<leader>fh`                   | Search help pages         |
| `<leader>n`                    | Show notification history |
| `:Lazy`                        | Inspect installed plugins |
| `:lua Snacks.picker.keymaps()` | Same as `<leader>f?`      |

## Run Lua

```vim
:lua print(vim.fn.getcwd())
:lua print(vim.inspect(list_netrw_directory_history()))
```
