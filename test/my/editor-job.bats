#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  export PATH="$HOME/bin:$BATS_TEST_DIRNAME/../../my/bin:$PATH"
  mkdir -p "$HOME/bin"
  cd -- "$HOME" || return
  touch note
  # shellcheck disable=SC2016
  printf '%s\n' '#!/bin/bash' 'echo EDITING' 'read -r line' 'echo "typed:$line"' >bin/editor
  chmod +x bin/editor
}

suspend_and_resume() {
  python3 - "$BASH" <<'PY'
import os, pty, select, signal, sys, time

pid, fd = pty.fork()
if pid == 0:
    os.environ["PS1"] = "$ "
    os.execv(sys.argv[1], [sys.argv[1], "--noprofile", "--norc", "-i"])

seen = b""


def until(marker):
    global seen
    deadline = time.time() + 10
    while marker not in seen:
        if time.time() > deadline:
            print(seen.decode(errors="replace"))
            os.kill(pid, signal.SIGKILL)
            sys.exit("timed out waiting for " + marker.decode())
        if select.select([fd], [], [], 0.1)[0]:
            seen += os.read(fd, 4096)
    seen = seen.split(marker, 1)[1]


def send(text):
    os.write(fd, text.encode())


send('eval "$(my init bash)"; EDITOR=editor\n')
send("my open note\n")
until(b"EDITING\r\n")
send("\x1a")
until(b"Stopped")
send("echo back-at-$((1+1))\n")
until(b"back-at-2")
send("fg\n")
send("hello\n")
until(b"typed:hello")
send("exit\n")
PY
}

@test "Ctrl-Z suspends the editor that my opens and fg brings it back" {
  run -0 suspend_and_resume
}
