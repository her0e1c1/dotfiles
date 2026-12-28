#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  unset GIT_DIR GIT_WORK_TREE RIPGREP_CONFIG_PATH
  export HOME="$BATS_TEST_TMPDIR/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  mkdir "$HOME"
  cd -- "$HOME" || return
  echo foo >a.txt
}

invoke_replace() {
  # shellcheck disable=SC2016
  bash -c 'source "$0" || exit
    my replace "$@"' "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" "$@"
}

@test "my replace previews a unified diff and never accepts a piped yes as confirmation" {
  run -0 --separate-stderr invoke_replace '*.txt' 's/foo/bar/' <<<y
  [[ $output == *'--- a/a.txt'*'+++ b/a.txt'*$'-foo\n+bar'* ]]
  [[ $stderr != *'[y/N]'* && $(<a.txt) == foo ]]
  run -0 invoke_replace --dry-run '*.txt' 's/foo/bar/'
  [[ $output == *'+bar'* && $output != *'[y/N]'* && $(<a.txt) == foo ]]
}

@test "my replace applies ordered substitutions to every matching basename with a trailing -y" {
  mkdir 'sub dir'
  printf 'foo foo' >'sub dir/b c.txt'
  chmod +x 'sub dir/b c.txt'
  echo foo >other.md
  run -0 invoke_replace '*.txt' 's/foo/bar/g' 's/bar/baz/g' -y
  [[ $output == *'+baz baz'* && $output != *'[y/N]'* ]]
  [[ $output == *$'-foo foo\n\\ No newline at end of file\n+baz baz\n\\ No newline at end of file'* ]]
  [[ $(<a.txt) == baz && $(<other.md) == foo ]]
  [[ -x 'sub dir/b c.txt' ]]
  cmp <(printf 'baz baz') 'sub dir/b c.txt'
}

@test "my replace scopes ** to a directory and saves exactly the previewed bytes" {
  mkdir -p src/lib
  echo foo >src/b.txt
  echo foo >src/lib/c.txt
  # shellcheck disable=SC2016
  run -0 invoke_replace 'src/**/*.txt' --yes 's/foo/$$/'
  [[ $(<a.txt) == foo ]]
  for file in src/b.txt src/lib/c.txt; do
    [[ $(<"$file") =~ ^[0-9]+$ && $output == *"+$(<"$file")"* ]]
  done
}

@test "my replace matches UTF-8 text by character and leaves other encodings byte for byte" {
  printf 'いろはあ\nかき\n' >u.txt
  printf '\x82\xa0x\n' >sjis.txt
  run -0 invoke_replace u.txt 's/[あい]/x/g' 's/^.//' -y
  [[ $(<u.txt) == $'ろはx\nき' ]]
  run -0 invoke_replace sjis.txt 's/x/y/' -y
  cmp <(printf '\x82\xa0y\n') sjis.txt
}

@test "my replace skips ignored, hidden and binary files even when the glob matches" {
  git init -q
  echo ignored.txt >.gitignore
  echo foo >ignored.txt
  echo foo >.hidden.txt
  printf 'foo\0bar' >binary.txt
  run -0 invoke_replace -y '*.txt' 's/foo/bar/'
  [[ $(<a.txt) == bar && $(<ignored.txt) == foo && $(<.hidden.txt) == foo ]]
  cmp <(printf 'foo\0bar') binary.txt
}

@test "my replace skips confirmation if no paths match or no lines change" {
  for pattern in '*.md' '*.txt'; do
    run -0 invoke_replace "$pattern" 's/missing/bar/'
    [[ $output == *'0 files would change'* && $output != *'[y/N]'* ]]
  done
}

@test "my replace reports invalid Perl without showing a deletion or applying it" {
  run -1 invoke_replace a.txt 's/foo/[' -y
  [[ $output == *'my replace: a.txt:'* && $output != *'--- a/a.txt'* && $(<a.txt) == foo ]]
}

@test "my replace refuses a binary result before applying" {
  run -1 invoke_replace a.txt 's/foo/\x00/' -y
  [[ $output == *'binary output'* && $(<a.txt) == foo ]]
}

@test "my replace previews without invoking an external diff" {
  mkdir -p .local/bin
  printf '#!/bin/sh\nexit 2\n' >.local/bin/diff
  chmod +x .local/bin/diff
  run -0 invoke_replace a.txt 's/foo/bar/' --dry-run
  [[ $output == *$'-foo\n+bar'* && $(<a.txt) == foo ]]
}

@test "my replace leaves files untouched if the diff cannot be printed even with -y" {
  run -1 bash -c 'source "$0" && my replace a.txt s/foo/bar/ -y 1</dev/null' "$BATS_TEST_DIRNAME/../../home/.config/shell/profile"
  [[ $(<a.txt) == foo ]]
}

@test "my replace leaves files untouched if the preview count cannot be printed even with -y" {
  run -1 bash -c 'source "$0" && my replace a.txt s/foo/bar/ -y 2</dev/null' "$BATS_TEST_DIRNAME/../../home/.config/shell/profile"
  [[ $output == *"+bar"* && $(<a.txt) == foo ]]
}

@test "my replace rejects edits made during substitution before showing a stale diff" {
  echo edited >other
  run -1 invoke_replace a.txt 's/foo/bar/; rename "other", "a.txt"' -y
  [[ $output == *'a.txt changed since it was read'* && $output != *'--- a/a.txt'* ]]
  [[ $(<a.txt) == edited ]]
}

@test "my replace documents the flags and rejects missing or conflicting arguments" {
  run -0 invoke_replace --help
  [[ $output == *'  my replace FILE_PATTERN '* && $output == *--dry-run* && $output == *--yes* ]]
  run -2 invoke_replace a.txt
  run -2 invoke_replace '[' 's/foo/bar/' -y
  run -2 invoke_replace a.txt b.txt 's/foo/bar/' -y
  run -2 invoke_replace -y a.txt 's/foo/bar/' --dry-run
  [[ $(<a.txt) == foo ]]
}

@test "my replace asks once after the diff, defaults to no, and saves on y" {
  echo foo >b.txt
  python3 - "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" <<'PY'
import os, subprocess, sys
from pathlib import Path

for reply, expected in [(b"\n", "foo"), (b"y\n", "bar")]:
    master, slave = os.openpty()
    os.write(master, reply)
    subprocess.run(["bash", "-c", 'source "$0" && my replace "*.txt" "s/foo/bar/"', sys.argv[1]],
                   stdin=slave, stdout=slave, stderr=slave, timeout=10, check=True)
    os.set_blocking(master, False)
    output = b""
    try:
        while True:
            output += os.read(master, 4096)
    except BlockingIOError:
        pass
    os.close(slave)
    os.close(master)
    prompt = b"Apply changes? [y/N]"
    assert output.count(prompt) == 1 and output.index(prompt) > output.rindex(b"+bar"), output
    for path in ["a.txt", "b.txt"]:
        assert Path(path).read_text() == expected + "\n"
PY
}
