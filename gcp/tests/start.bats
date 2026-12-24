#!/usr/bin/env bats
# mise runs on the host. The container runs every file without this tag.
# bats file_tags=host

# Open sessions with the gcp command from a directory outside the repository. Standard input holds
# the lines that the user would type. A copy of the checkout with a stub launcher stands in for
# ~/dotfiles/gcp, so no test starts a container or reaches Google Cloud.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  local home="$BATS_TEST_DIRNAME/../../home"
  gcp="$home/.local/bin/gcp"
  # mise keeps its tools below the real home directory.
  export MISE_DATA_DIR="${MISE_DATA_DIR:-$HOME/.local/share/mise}"
  export HOME="$BATS_TEST_TMPDIR/home" MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  mkdir -p "$HOME/dotfiles/gcp" "$HOME/.config/gcp" "$BATS_TEST_TMPDIR/else where"
  cp -R -- "$BATS_TEST_DIRNAME"/../{mise.toml,start.sh,target.sh,bin} "$HOME/dotfiles/gcp/"
  # The stub prints the target and its arguments.
  # shellcheck disable=SC2016
  printf '#!/bin/sh\necho "launcher: ${GCP_TARGET-unset} $*"\n' >"$HOME/dotfiles/gcp/run.sh"
  chmod +x "$HOME/dotfiles/gcp/run.sh"
  ln -s "$(cd -- "$home/.config/shell" && pwd)" "$HOME/.config/shell"
  echo 'source ~/.config/shell/profile' >"$HOME/.bashrc"
  # The profile warns without a name.
  git config --global user.name tester
  touch "$HOME/.config/gcp/foo-dev.env" "$HOME/.config/gcp/foo-prod.env"
  unset GCP_TARGET
  cd -- "$BATS_TEST_TMPDIR/else where" || return
}

# Without a terminal, the session does not read the profile until its first line starts an
# interactive shell, which reads the lines after it.
@test "a session runs gcloud, bq, kubectl and k9s of gcp/bin with the named target" {
  GCP_TARGET=foo-prod run -0 --separate-stderr "$gcp" start foo-dev <<'LINES'
exec bash -i
type -P gcloud bq kubectl k9s
gcloud 'two words'
bq
kubectl
k9s
LINES
  bin=$(cd -- "$HOME/dotfiles/gcp/bin" && pwd -P)
  diff -u - <(tail -n +2 <<<"$output") <<EOF
$bin/gcloud
$bin/bq
$bin/kubectl
$bin/k9s
launcher: foo-dev gcloud two words
launcher: foo-dev bq
launcher: foo-dev kubectl
launcher: foo-dev k9s
EOF
}

@test "a session starts in the caller's directory and says how to leave" {
  run -0 --separate-stderr "$gcp" start foo-dev <<<pwd
  diff -u - <(echo "$output") <<EOF
gcloud, bq, kubectl and k9s work until you type exit.
$(pwd -P)
EOF
}

@test "a session takes the selected target when none is named" {
  GCP_TARGET=foo-prod run -0 --separate-stderr "$gcp" start <<<'printenv GCP_TARGET'
  [[ ${lines[1]} == foo-prod ]]
}

@test "without a target, a session still opens for the first sign-in and says how to choose one" {
  run -0 --separate-stderr "$gcp" start <<<'echo opened'
  grep -F 'No target is selected. Choose one with gcp_use.' <<<"$output"
  grep -Fx opened <<<"$output"
}

@test "an unsafe name or a target without a file opens no session" {
  run -2 --separate-stderr "$gcp" start ../escaped <<<'echo opened'
  grep -F 'A target needs a name like foo-dev' <<<"$stderr"
  [[ -z $output ]]
  run -2 --separate-stderr "$gcp" start foo-qa <<<'echo opened'
  grep -F 'gcp add-target foo-qa --project' <<<"$stderr"
  [[ -z $output ]]
}

@test "leaving a session after a failed command is no error" {
  run -0 --separate-stderr "$gcp" start foo-dev <<<'exit 7'
}

@test "mise in a session still finds the tasks of ~/dotfiles" {
  printf '[tasks.sync]\nrun = "echo ran-sync"\n' >"$HOME/dotfiles/mise.toml"
  run -0 --separate-stderr "$gcp" start foo-dev <<<'mise -C ~/dotfiles/gcp run sync'
  grep -Fx ran-sync <<<"$output"
}
