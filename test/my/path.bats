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
__my_insert_paths
printf '%s|%s' "${READLINE_LINE:0:READLINE_POINT}" "${READLINE_LINE:READLINE_POINT}"
SH
}

@test "Ctrl-T quotes each selected path and keeps the input after the cursor" {
  local special
  # shellcheck disable=SC2016
  special='$(touch ran)'$'\nnext'
  printf '%s\0' 'my file' "$special" >selection
  run -0 insert_paths
  [[ $output == "cp --from=./my\\ file $(printf '%q' "$special") | dest" && ! -e ran ]]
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
