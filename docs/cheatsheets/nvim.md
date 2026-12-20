# Neovim Cheatsheet

`<leader>` is Space.

## Frequently Used

| Key                  | Purpose                                                              |
| -------------------- | -------------------------------------------------------------------- |
| `/` / `?`            | Search forward / backward                                            |
| `n` / `N`            | Repeat the search in the same / opposite direction                   |
| `H` / `M` / `L`      | Move to the top, middle or bottom of the window                      |
| `j` / `k`            | Move down / up one logical line                                      |
| `s` / `S`            | Substitute a character / line                                        |
| `f` / `F`, `t` / `T` | Move to or just before a character, forward / backward               |
| `;` / `,`            | Repeat the character search in the same / opposite direction         |
| `<leader>sb`         | Pick a line in this buffer using the cursor word or visual selection |
| `<leader>sf`         | Jump with Flash                                                      |
| `<leader>z`          | Toggle zen mode                                                      |
| `<leader>uw`         | Toggle line wrap                                                     |
| `<leader>m`          | Render Markdown in glow                                              |
| `:e`                 | Reload the current buffer                                            |
| `:checkhealth`       | Run health checks                                                    |

## Choose a Starting Directory

The last letter selects the starting point. Lowercase uses the current file's directory, the directory shown in netrw, or the working directory for unnamed and other non-file buffers. Uppercase uses the project root shown by `:LazyRoot`.

| Action                                      | Current directory             | Project root                    |
| ------------------------------------------- | ----------------------------- | ------------------------------- |
| Find files                                  | `<leader>ff`                  | `<leader>fF`, `<leader><space>` |
| Find Git files                              | `<leader>fg`                  | `<leader>fG`                    |
| Pick recent files                           | `<leader>fr`, `<leader>r`     | `<leader>fR`, `<leader>R`       |
| Grep                                        | `<leader>sg`                  | `<leader>sG`, `<leader>/`       |
| Grep the cursor word or visual selection    | `<leader>sw`                  | `<leader>sW`                    |
| Open Snacks explorer (`p` goes to parent)   | `<leader>e`, `<leader>fe`     | `<leader>E`, `<leader>fE`       |
| Open netrw                                  | `<leader>o`                   | `<leader>O`                     |
| List files and directories                  | `<leader>l`                   | `<leader>L`                     |
| Pick a subdirectory                         | `<leader>j` (direct children) | `<leader>J` (recursive)         |
| Open a terminal                             | `<leader>ft`                  | `<leader>fT`                    |
| Browse Git commits affecting this directory | `<leader>gl`                  | `<leader>gL`                    |
| Open Lazygit (if installed)                 | `<leader>gg`                  | `<leader>gG`                    |

Use `<leader>fh` for netrw directory history, `<leader>fc` for Neovim config files and `<leader>:` for command history.

## Buffers

| Key                       | Purpose                          |
| ------------------------- | -------------------------------- |
| `[b` / `]b`               | Go to the previous / next buffer |
| `<leader>bb`              | Switch to the alternate buffer   |
| `<leader>fb`, `<leader>,` | Pick a buffer                    |
| `<leader>bd`              | Delete the buffer                |

## Netrw

Open netrw with `<leader>o` or `<leader>O`. These keys, including the [custom mappings](../../neovim/nvim/after/ftplugin/netrw.lua), work only in netrw buffers.

| Key       | Purpose                                       |
| --------- | --------------------------------------------- |
| `<Enter>` | Open the file or directory                    |
| `-`, `p`  | Go to the parent directory                    |
| `%`, `a`  | Create a file                                 |
| `d`       | Create a directory                            |
| `R`       | Rename the file or directory                  |
| `D`       | Delete the file or directory                  |
| `b`       | Pick a buffer                                 |
| `f` / `F` | Find files from this directory / project root |
| `l` / `L` | List entries in this directory / project root |
| `r`       | Reverse the sort order                        |
| `o`       | Open the entry in a horizontal split          |
| `?`       | Show netrw keymaps                            |
| `g?`      | Open `:help netrw-browse-maps`                |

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

The [dashboard](../../neovim/nvim/lua/custom/dashboard.lua) uses the working directory for `f`, `g`, `d`, `r`, `o` and `l`.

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
| `O` | Open the project root in netrw    |
| `h` | Pick from netrw directory history |
| `l` | Pick directory entries            |
| `q` | Quit all windows                  |

## Run Lua

```vim
:lua print(vim.fn.getcwd())
:lua require("custom.dir_pickers").netrw_history()
```
