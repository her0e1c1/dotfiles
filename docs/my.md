# How `my` works and how to extend it

## Bash integration

[Cobra](https://github.com/spf13/cobra) parses the commands and prints the help.
[Tab](../my/completion.sh) asks its hidden `__completeNoDesc` command for the choices.
[The Bash function](../my/my.sh) saves pending commands with `history -a` before `my ch clean`.
It passes the shell's history path and profile status only for that invocation.

The prompt, `cdls` and `open_file` call `__my_hook` instead, which prints a repeated message only
once. `my --record PATH` adds a file to the file history and anything else to the directory
history.

For actions that use shell state, Go writes the selected text followed by a newline and
a fixed action name to file descriptor 3. Bash reads the name from the end and passes the
text as a quoted argument or clipboard input. This lets `my go` change the caller's directory
and preserves multiline selections. Standard output stays connected to the terminal or pipe.

## Add a subcommand

1. Write a function under `my/` that returns a `*cobra.Command`. [port.go](../my/port.go) builds
   `my port` with its alias `pt` and its actions. The help and Tab completion follow from it.
2. Check the arguments in `Args`. Cobra then prints the mistake with the usage, and `my` returns 2.
   An error from `RunE` is printed alone and returns 1, or the exit code of the failed program.
3. Add the command to `newCommand` in [command.go](../my/command.go).
4. Add the command to the shell cheatsheet.
5. Cover the command in [test/my/](../test/my/), and its pure functions in a Go test beside the
   code. `MISE_ENV=ci mise run test` runs both.

## Add a setting

To add a setting, extend `settings` and its defaults in [settings.go](../my/settings.go) and add the
commented line to [my.toml](../home/.config/my/my.toml). A Go test fails when the two differ.
