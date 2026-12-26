# my

`my` searches recent work, manages history, inspects TCP ports, looks up IP addresses and
checks the shell setup. [`my env`](env.go) shows the active mise, Git, Docker, Google Cloud
and kubectl settings. The [shell cheatsheet](../docs/cheatsheets/shell-cli.md) lists commands
and examples.

## Build and run

`mise run sync` builds `my/bin/my` in the installed checkout. For development, run these
commands from the repository root in Bash.

```bash
mise run my:build
source home/.config/shell/profile
my env
MISE_ENV=ci mise run test
```

The [profile](../home/.config/shell/profile) follows its own symlink to find the binary in
the same checkout. Rebuild after changing Go code. The test task does this automatically.
Opening a shell and using `my` require no compiler.

Without the binary, a new shell prints the build command once. Until it is built, the prompt
records no directories or files, Tab offers nothing for `my`, and `my` itself fails with the
same message. An open shell picks up the binary as soon as it exists.

The build stores checksums of `go.mod`, `go.sum` and the Go sources except tests in
`my/bin/my.sources`.
`mise run doctor` compares them with `~/dotfiles`, so it also reports a binary that a failed build
left behind after a pull. `mise run doctor-fix` builds it again.

## Bash integration

[One table](command.go) lists every command. Dispatch, the help and
[Tab choices](completion.go) come from it.
[The Bash function](my.sh) saves pending commands with `history -a` before `my ch clean`.
It passes the shell's history paths and profile status only for that invocation.

For actions that use shell state, Go writes the selected text followed by a newline and
a fixed action name to file descriptor 3. Bash reads the name from the end and passes the
text as a quoted argument or clipboard input. This lets `my go` change the caller's directory
and preserves multiline selections. Standard output stays connected to the terminal or pipe.

## Add a subcommand

1. Add a Go handler under `my/`. [port.go](port.go) handles both `my port` and `my pt`. Return
   `errUsage` for wrong arguments.
2. Add its names, usage, actions and handler to the table in [command.go](command.go). If Tab
   offers words after an action, add a function for them in [completion.go](completion.go).
3. Add the command to the shell cheatsheet.
4. Cover the command in [test/my/](../test/my/), and its pure functions in a Go test beside the
   code. `MISE_ENV=ci mise run test` runs both.
