# Neovim Cheatsheet

Commands and this config's custom keymaps.

## Frequently Used

| Key            | Purpose                                                                                                                    |
| -------------- | -------------------------------------------------------------------------------------------------------------------------- |
| `/`            | Open the buffer lines picker seeded with the word under the cursor (normal and visual modes; replaces standard `/` search) |
| `H` / `L`      | Go to previous / next buffer (the open files shown along the top)                                                          |
| `<leader>/`    | grep across the project                                                                                                    |
| `<leader>z`    | zen mode                                                                                                                   |
| `<leader>uw`   | toggle line wrap                                                                                                           |
| `<leader>m`    | render Markdown in glow                                                                                                    |
| `:e`           | Reload the current buffer                                                                                                  |
| `:checkhealth` | Run health checks                                                                                                          |

## Find Files

| Key                             | Purpose                                                                                |
| ------------------------------- | -------------------------------------------------------------------------------------- |
| `<leader><space>`, `<leader>fF` | Open files from the project root                                                       |
| `<leader>ff`                    | Find files from the current buffer's directory (working directory for unnamed buffers) |
| `<leader>fr`, `<leader>r`       | Open recent files                                                                      |
| `<leader>fc`                    | Find Neovim config files                                                               |
| `<leader>:`                     | Command history                                                                        |

## Find Directories

| Key         | Purpose                                                                |
| ----------- | ---------------------------------------------------------------------- |
| `<leader>E` | Open Snacks explorer at the buffer's directory (`p` goes to parent)    |
| `<leader>o` | Open the current buffer's directory in netrw                           |
| `<leader>j` | Pick subdirectories (max depth 1) under the current buffer's directory |
| `<leader>D` | Pick recursive subdirectories under the project root                   |
| `<leader>l` | Pick sorted entries from the current buffer's directory                |
| `<leader>O` | Pick from netrw directory history                                      |

## Buffers

| Key                       | Purpose                                |
| ------------------------- | -------------------------------------- |
| `H` / `L`                 | Go to previous / next buffer           |
| `<leader>fb`, `<leader>L` | Pick a buffer (`<leader>L` is a remap) |
| `<leader>bd`              | Delete the buffer                      |

## Netrw

Open netrw with `o` from the dashboard or `:e .` from anywhere.
The [custom mappings](../../neovim/nvim/after/ftplugin/netrw.lua) apply only to netrw buffers.

| Key       | Purpose                                          |
| --------- | ------------------------------------------------ |
| `<Enter>` | Open file or enter directory                     |
| `-`, `p`  | Go to parent directory (`p` remaps `-`)          |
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

## Insert and Command-line Modes

| Key     | Purpose                           |
| ------- | --------------------------------- |
| `<C-w>` | Delete the word before the cursor |

## Snacks Picker

| Key     | Purpose                           |
| ------- | --------------------------------- |
| `<C-q>` | Send results to the quickfix list |

## Discovery

| Key / Command | Purpose                                                     |
| ------------- | ----------------------------------------------------------- |
| `<leader>f?`  | Search available keymaps                                    |
| `<leader>sh`  | Search help pages                                           |
| `:messages`   | Show messages (Snacks and Noice notifications are disabled) |
| `:Lazy`       | Inspect installed plugins                                   |

## Dashboard

The [dashboard actions](../../neovim/nvim/lua/custom/dashboard.lua) for `d`, `o`, and `l` use the working directory.

| Key | Purpose                                                    |
| --- | ---------------------------------------------------------- |
| `f` | Find files                                                 |
| `g` | Live grep                                                  |
| `d` | Pick subdirectories of the working directory (max depth 3) |
| `r` | Open recent files                                          |
| `c` | Find Neovim config files                                   |
| `?` | Show keymaps                                               |
| `s` | Restore session                                            |
| `o` | Open the working directory in netrw                        |
| `O` | Pick from netrw directory history                          |
| `l` | Pick directory entries of the working directory            |
| `q` | Quit all windows                                           |

## Run Lua

```vim
:lua print(vim.fn.getcwd())
:lua require("custom.dir_pickers").netrw_history()
```
