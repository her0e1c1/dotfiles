# Neovim

Run these commands from the repository root. The tasks use Docker Compose.

| Command                        | Purpose                                     |
| ------------------------------ | ------------------------------------------- |
| `mise run nvim:build`          | Build the image for the host architecture.  |
| `mise run nvim:build-no-cache` | Rebuild the image without the Docker cache. |
| `mise run nvim:build-arm64`    | Build the image for ARM64.                  |
| `mise run nvim:build-x86_64`   | Build the image for x86-64.                 |
| `mise run nvim:run`            | Start a one-off Neovim container.           |

To open files in your current directory, run `n [args...]` or
`nvim_start [args...]` from your configured shell.

The maintained cheatsheet lives in [../docs/cheatsheets/nvim.md](../docs/cheatsheets/nvim.md).

For the full index, see [../docs/cheatsheets/README.md](../docs/cheatsheets/README.md).
