#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  export PATH="$HOME/bin:$BATS_TEST_DIRNAME/../../my/bin:$PATH"
  mkdir -p "$HOME/bin"
  cd -- "$HOME" || return
  cat >bin/fzf <<'SH'
#!/bin/bash
printf '%s\n' "$@" >args
[[ -e selection ]] || exit 130
cat selection
SH
  chmod +x bin/fzf
}

insert_paths() {
  bash <<'SH'
eval "$(my init bash)"
READLINE_LINE='cp --from=./my\ fi dest'
READLINE_POINT=18
my_readline path
printf '%s|%s' "${READLINE_LINE:0:READLINE_POINT}" "${READLINE_LINE:READLINE_POINT}"
SH
}

@test "Ctrl-T quotes each selected path and keeps the input after the cursor" {
  local special
  # shellcheck disable=SC2016
  special='$(touch ran)'$'\nnext'
  printf '%s\0' 'my file' "$special" >selection
  run -0 insert_paths
  [[ $output == "cp --from=./my\\ file '$special' | dest" && ! -e ran ]]
  grep -Fx -- '--query=my fi' args
  grep -Fx -- '--multi' args
  grep -Fx -- '--header' args
  grep -F 'Tab: select multiple' args
  grep -Fx -- '--tiebreak=pathname,index' args
}

@test "cancelling Ctrl-T leaves the input and cursor intact" {
  run -0 insert_paths
  [[ $output == 'cp --from=./my\ fi| dest' ]]
  [[ -e args ]]
}

@test "my_readline keeps a multibyte prefix and a suffix including a newline" {
  printf '%s\0' 'file' >selection
  bash -e <<'SH'
eval "$(my init bash)"
READLINE_LINE=$'echo 日本語 fi\nnext'
READLINE_POINT=${#READLINE_LINE}
((READLINE_POINT -= 5))
my_readline path
[[ ${READLINE_LINE:0:READLINE_POINT} == 'echo 日本語 file ' ]]
[[ ${READLINE_LINE:READLINE_POINT} == $'\nnext' ]]
SH
}

@test "the path picker keeps its NUL output outside a binding and validates insert arguments first" {
  printf 'a\0b\0' >selection
  my path 'cat x' >picked
  cmp <(printf 'cat \0a\0b\0') picked
  run -2 my path --insert -- left right
  run -2 bash -c 'eval "$(my init bash)"; my path --insert left'
}

@test "Ctrl-T finds and replaces a path it already inserted" {
  local name
  for name in 'a b(1).txt' '日本語/file' "it's [id]=\$x.txt"; do
    printf '%s\0' "$name" >selection
    NAME=$name bash -e <<'SH'
eval "$(my init bash)"
READLINE_LINE='cat ' READLINE_POINT=4
my_readline path
inserted=$READLINE_LINE
eval "set -- $inserted"
[[ $# == 2 && $2 == "$NAME" ]]
READLINE_LINE=${READLINE_LINE% }
READLINE_POINT=${#READLINE_LINE}
my_readline path
[[ $READLINE_LINE == "$inserted" ]]
SH
    grep -Fx -- "--query=$name" args
  done
}
