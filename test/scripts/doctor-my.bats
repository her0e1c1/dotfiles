#!/usr/bin/env bats

# Run the real doctor.sh on a copy of this checkout and the binary that mise run test built in it.
# test/installer/wsl.bats covers the rebuild with the real compiler.

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  dotfiles="$HOME/dotfiles"
  mkdir -p "$dotfiles/home" "$HOME/bin"
  cp -R "$BATS_TEST_DIRNAME"/../../{scripts,my} "$dotfiles/"
  # The other steps would report what the temporary home lacks.
  printf '[wsl]\n%s = ["repositories"]\n%s = ["my"]\n%s = ["repositories"]\n' install sync system \
    >"$dotfiles/scripts/targets.toml"
  export OSTYPE=linux-gnu PATH="$HOME/bin:$PATH"
  cat >"$HOME/bin/mise" <<'STUB'
#!/bin/bash
echo "mise $*" >>"$HOME/calls"
exit 1
STUB
  chmod +x "$HOME/bin/mise"
}

# The copy is not a Git checkout, which doctor also reports, so look only for the finding on my.
finding='❌ Missing or outdated my binary'

doctor() {
  run bash "$dotfiles/scripts/doctor.sh" wsl "$@"
  [[ $output == *"Checking wsl"* ]]
}

@test "doctor accepts a binary built from the current sources" {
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

  echo 'package main' >"$dotfiles/my/added.go"
  doctor
  [[ $output == *"$finding"* ]]
  rm "$dotfiles/my/added.go" "$dotfiles/my/ip.go"
  doctor
  [[ $output == *"$finding"* ]]
}

@test "doctor ignores Go tests, which are not part of the binary" {
  echo 'package main' >"$dotfiles/my/added_test.go"
  doctor
  [[ $output != *"$finding"* ]]
}

@test "doctor reports a missing binary and one without checksums" {
  rm "$dotfiles/my/bin/my.sources"
  doctor
  [[ $output == *"$finding"* ]]
  rm -r "$dotfiles/my/bin"
  doctor
  [[ $output == *"$finding"* ]]
}

@test "doctor --fix rebuilds an outdated binary and still reports it when the build fails" {
  echo '// pulled' >>"$dotfiles/my/main.go"
  doctor --fix
  [[ $status -ne 0 && $output == *"Fixing my..."* ]]
  grep -Fx "mise -C $dotfiles run my:build" "$HOME/calls"
  [[ ${output##*"Fixing my..."} == *"$finding"* ]]
}

@test "a failed build keeps the old checksums, so the old binary still counts as outdated" {
  printf '#!/bin/bash\nexit 1\n' >"$HOME/bin/go"
  chmod +x "$HOME/bin/go"
  echo '// pulled' >>"$dotfiles/my/main.go"
  run -1 "$dotfiles/scripts/my-binary.sh" build
  run -1 "$dotfiles/scripts/my-binary.sh" check
}
