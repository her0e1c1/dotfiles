# Neovim Cheatsheet

Commands and this config's custom keymaps.

## Frequently Used

| Key            | Purpose                                                                                                      |
| -------------- | ------------------------------------------------------------------------------------------------------------ |
| `/`            | Pick a buffer line, starting from the word under the cursor (normal and visual modes; replaces standard `/`) |
| `H` / `L`      | Go to the previous / next buffer                                                                             |
| `<leader>/`    | Grep across the project                                                                                      |
| `<leader>z`    | Toggle zen mode                                                                                              |
| `<leader>uw`   | Toggle line wrap                                                                                             |
| `<leader>m`    | Render Markdown in glow                                                                                      |
| `:e`           | Reload the current buffer                                                                                    |
| `:checkhealth` | Run health checks                                                                                            |

## Find Files

| Key                             | Purpose                                                                      |
| ------------------------------- | ---------------------------------------------------------------------------- |
| `<leader><space>`, `<leader>fF` | Find files in the project root                                               |
| `<leader>ff`                    | Find files in the buffer's directory (working directory for unnamed buffers) |
| `<leader>fr`, `<leader>r`       | Open recent files                                                            |
| `<leader>fc`                    | Find Neovim config files                                                     |
| `<leader>:`                     | Command history                                                              |

## Find Directories

| Key         | Purpose                                                             |
| ----------- | ------------------------------------------------------------------- |
| `<leader>E` | Open Snacks explorer at the buffer's directory (`p` goes to parent) |
| `<leader>o` | Open the buffer's directory in netrw                                |
| `<leader>j` | Pick direct subdirectories of the buffer's directory                |
| `<leader>D` | Pick subdirectories of the project root, recursively                |
| `<leader>l` | Pick entries in the buffer's directory                              |
| `<leader>O` | Pick from netrw directory history                                   |

## Buffers

| Key                       | Purpose                      |
| ------------------------- | ---------------------------- |
| `H` / `L`                 | Go to previous / next buffer |
| `<leader>fb`, `<leader>L` | Pick a buffer                |
| `<leader>bd`              | Delete the buffer            |

## Netrw

Open netrw with `o` from the dashboard or `:e .` from anywhere. These keys, including the [custom mappings](../../neovim/nvim/after/ftplugin/netrw.lua), work only in netrw buffers.

| Key       | Purpose                           |
| --------- | --------------------------------- |
| `<Enter>` | Open the file or directory        |
| `-`, `p`  | Go to the parent directory        |
| `%`, `a`  | Create a file                     |
| `d`       | Create a directory                |
| `R`       | Rename the file or directory      |
| `D`       | Delete the file or directory      |
| `b`       | Pick a buffer                     |
| `f`       | Find files in the project root    |
| `r`       | Open recent files                 |
| `o`       | Pick from netrw directory history |
| `l`       | Pick entries in the directory     |
| `?`       | Show netrw keymaps                |
| `g?`      | Open `:help netrw-browse-maps`    |

## Basics

| Key     | Purpose                                                           |
| ------- | ----------------------------------------------------------------- |
| `:w`    | Save the current buffer                                           |
| `:q`    | Quit the current window                                           |
| `:qa`   | Quit all windows                                                  |
| `<C-q>` | Enter Visual Block mode where `<C-v>` pastes, as on Windows       |
| `<C-w>` | Delete the word before the cursor (insert and command-line modes) |
| `<C-q>` | Send results to the quickfix list (Snacks picker)                 |

## Discovery

| Key / Command | Purpose                                                     |
| ------------- | ----------------------------------------------------------- |
| `<leader>f?`  | Search available keymaps                                    |
| `<leader>sh`  | Search help pages                                           |
| `:messages`   | Show messages (Snacks and Noice notifications are disabled) |
| `:Lazy`       | Inspect installed plugins                                   |

## Dashboard

The [dashboard](../../neovim/nvim/lua/custom/dashboard.lua) keys `d`, `o`, and `l` act on the working directory.

| Key | Purpose                           |
| --- | --------------------------------- |
| `f` | Find files                        |
| `g` | Live grep                         |
| `d` | Pick subdirectories (max depth 3) |
| `r` | Open recent files                 |
| `c` | Find Neovim config files          |
| `?` | Show keymaps                      |
| `s` | Restore the session               |
| `o` | Open netrw                        |
| `O` | Pick from netrw directory history |
| `l` | Pick directory entries            |
| `q` | Quit all windows                  |

## Run Lua

```vim
:lua print(vim.fn.getcwd())
:lua require("custom.dir_pickers").netrw_history()
```
