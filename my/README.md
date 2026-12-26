# my

`my` is a Bash function for navigating recent work, managing history, inspecting TCP ports,
looking up IP addresses and checking the shell setup. [`my env`](env.sh) shows the active
mise, Git, Docker, Google Cloud and kubectl settings. See the
[shell cheatsheet](../docs/cheatsheets/shell-cli.md) for commands and examples.

The [profile](../home/.config/shell/profile) sources [my.sh](my.sh) before it cleans command
history at startup. Running in the current shell lets `my go` change directories and
`my ch clean` save pending commands with `history -a`.

## Add a subcommand

1. Define the handler in a file under `my/`. For example, [port.sh](port.sh) handles both
   `my port` and `my pt`. Keep helpers shared with other shell commands in the profile.
2. Source the file in [my.sh](my.sh), route the command in `my()` and update `_my_usage`.
3. Add Tab choices in [completion.sh](completion.sh) and examples in the shell cheatsheet.
4. Cover the command in `tests/my-<subject>.bats` and run `MISE_ENV=ci mise run test` from the repository root.
