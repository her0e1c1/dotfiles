# my

`my` searches recent work, manages history, inspects TCP ports, looks up IP addresses and
checks the shell setup. [`my replace`](replace.go) previews edits across files with ripgrep,
Perl and diff. [`my env`](env.go) shows the active mise, Git, Docker, Google Cloud and kubectl
settings. The [shell cheatsheet](../docs/cheatsheets/shell-cli.md) lists commands and examples.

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
same message. So do the pickers that need it: `cd` and `vim` without arguments. An open shell picks up the binary as soon as it exists.

The build stores checksums of `go.mod`, `go.sum` and the Go sources except tests in
`my/bin/my.sources`.
`mise run doctor` compares them with `~/dotfiles`, so it also reports a binary that a failed build
left behind after a pull. `mise run doctor-fix` builds it again.

## Settings

[my.toml](../home/.config/my/my.toml) lists every setting with its default as a comment.
`mise run sync` links it to `~/.config/my/my.toml`, so all machines share it. Edit it like any
other file under `home/`: uncomment a line, change the value and commit. No rebuild is needed.

A missing file means the defaults. An unknown setting or a wrong value stops the commands that
read a setting, with the path and the mistake: `my dh`, `my fh`, `my rh`, `my go`,
`my ip global`, `my port kill` and highlighted lists. `my doctor` checks the whole file.

The prompt, `cd` and opening a file also read it, to find the history to update. A mistake stops
the recording, because the default file could be the wrong one. The shell shows the message once
and records again after you fix the file. `cd` with a directory and Tab keep working.

## Docs

- [How `my` works and how to extend it](../docs/my.md)
