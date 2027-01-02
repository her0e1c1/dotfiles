#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  export XDG_STATE_HOME="$HOME/state"
  dotfiles="$HOME/dotfiles"
  binary="$HOME/.local/bin/my"
  mkdir -p "$dotfiles/home" "$HOME/bin"
  cp -R "$BATS_TEST_DIRNAME"/../../{scripts,my} "$dotfiles/"
  printf '[macos]\n%s = ["repositories"]\n%s = ["my"]\n%s = ["repositories"]\n' install sync system \
    >"$dotfiles/scripts/targets.toml"
  export OSTYPE=darwin24 PATH="$HOME/bin:$PATH"
  cat >"$HOME/bin/mise" <<'STUB'
#!/bin/bash
echo "mise $*" >>"$HOME/calls"
exit 1
STUB
  cat >"$HOME/bin/go" <<'STUB'
#!/bin/bash
[[ $1 == install ]] || exit 1
mkdir -p "$GOBIN" && cp bin/my "$GOBIN/my"
STUB
  chmod +x "$HOME/bin/mise" "$HOME/bin/go"
  "$dotfiles/scripts/my-binary.sh" install
}

finding='❌ Missing or outdated my binary'

doctor() {
  run bash "$dotfiles/scripts/doctor.sh" macos "$@"
  [[ $output == *"Checking macos"* ]]
}

@test "doctor accepts the installed my even when the development build is gone" {
  rm -r "$dotfiles/my/bin"
  doctor
  [[ $output != *"$finding"* ]]
  [[ ! -e "$HOME/calls" ]]
}

@test "doctor reports a binary that is older than an edited, added or removed source" {
  echo '// pulled' >>"$dotfiles/my/main.go"
  doctor
  [[ $output == *"$finding"* ]]
  cp "$BATS_TEST_DIRNAME/../../my/main.go" "$dotfiles/my/"
  doctor
  [[ $output != *"$finding"* ]]

  echo 'echo pulled' >>"$dotfiles/my/internal/command/init/init.bash"
  doctor
  [[ $output == *"$finding"* ]]
  cp "$BATS_TEST_DIRNAME/../../my/internal/command/init/init.bash" "$dotfiles/my/internal/command/init/"
  doctor
  [[ $output != *"$finding"* ]]

  echo 'package main' >"$dotfiles/my/added.go"
  doctor
  [[ $output == *"$finding"* ]]
  rm "$dotfiles/my/added.go" "$dotfiles/my/internal/command/init/command.go"
  doctor
  [[ $output == *"$finding"* ]]
}

@test "doctor notices source changes in internal packages" {
  echo >>"$dotfiles/my/internal/command/snippet/command.go"
  doctor
  [[ $output == *"$finding"* ]]
}

@test "doctor ignores unit tests, CLI tests and their fixtures" {
  echo 'package main' >"$dotfiles/my/added_test.go"
  echo 'package snippet' >"$dotfiles/my/internal/command/snippet/added_test.go"
  echo 'package cli_test' >"$dotfiles/my/test/added_test.go"
  echo 'echo fixture' >"$dotfiles/my/test/fixture.bash"
  doctor
  [[ $output != *"$finding"* ]]
}

@test "doctor reports missing installation checksums" {
  rm "$XDG_STATE_HOME/dotfiles/my.cksum"
  doctor
  [[ $output == *"$finding"* ]]
}

@test "doctor reports a replaced or missing my even when the development build exists" {
  echo replaced >"$binary"
  doctor
  [[ $output == *"$finding"* ]]
  rm "$binary"
  doctor
  [[ $output == *"$finding"* ]]
}

@test "doctor --fix rebuilds an outdated binary and still reports it when the build fails" {
  echo '// pulled' >>"$dotfiles/my/main.go"
  doctor --fix
  [[ $status -ne 0 && $output == *"Fixing my..."* ]]
  grep -Fx "mise -C $dotfiles run my:install" "$HOME/calls"
  [[ ${output##*"Fixing my..."} == *"$finding"* ]]
}

@test "a failed installation leaves the previous executable and checksums in place" {
  printf '#!/bin/bash\nexit 1\n' >"$HOME/bin/go"
  chmod +x "$HOME/bin/go"
  echo '// pulled' >>"$dotfiles/my/main.go"
  run -1 "$dotfiles/scripts/my-binary.sh" install
  cmp "$binary" "$dotfiles/my/bin/my"
  run -1 "$dotfiles/scripts/my-binary.sh" check
  cp "$BATS_TEST_DIRNAME/../../my/main.go" "$dotfiles/my/"
  run -0 "$dotfiles/scripts/my-binary.sh" check
}
