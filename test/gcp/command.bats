#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  gcp="$BATS_TEST_DIRNAME/../../home/.local/bin/gcp"
  export MISE_DATA_DIR="${MISE_DATA_DIR:-$HOME/.local/share/mise}"
  export HOME="$BATS_TEST_TMPDIR/home" MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  mkdir -p "$HOME/dotfiles/gcp" "$BATS_TEST_TMPDIR/elsewhere"
  cp -- "$BATS_TEST_DIRNAME/../../gcp/mise.toml" "$HOME/dotfiles/gcp/"
  printf '#!/bin/sh\npwd -P\nprintf "%%s\\n" "$@"\n' >"$HOME/dotfiles/gcp/run.sh"
  chmod +x "$HOME/dotfiles/gcp/run.sh"
  printf '[tasks.sync]\nrun = "echo ran-sync"\n' >"$HOME/dotfiles/mise.toml"
  cd -- "$BATS_TEST_TMPDIR/elsewhere" || return
}

@test "gcp runs a task of ~/dotfiles/gcp from another directory and passes its arguments on" {
  run -0 --separate-stderr "$gcp" sql-backup --description 'before release'
  diff -u - <(echo "$output") <<EOF2
$(cd -- "$HOME/dotfiles/gcp" && pwd -P)
bash
scripts/mysql/backup.sh
--description=before release
EOF2
}

@test "gcp cb reads each TOML edit from a standalone checkout without invoking my" {
  cp "$BATS_TEST_DIRNAME/../../gcp/target.sh" "$HOME/dotfiles/gcp/"
  ln -s "$BATS_TEST_DIRNAME/../../gcp/config.sh" "$HOME/dotfiles/gcp/"
  mkdir -p "$HOME/bin" "$HOME/.config/gcp"
  cat >"$HOME/bin/my" <<'SH'
#!/bin/sh
touch "$HOME/called-my"
exit 99
SH
  chmod +x "$HOME/bin/my"
  export GCP_TARGET=dev PATH="$HOME/bin:$PATH"
  unset CLOUDSDK_CORE_PROJECT
  for branch in main release; do
    cat >"$HOME/.config/gcp/dev.toml" <<TOML
project = "demo-project"
location = "global"
[cb.api]
trigger = "deploy-api"
branch = "$branch"
TOML
    run -0 --separate-stderr "$gcp" cb trigger api --dry-run
    grep -Fx "gcloud builds triggers run deploy-api '--project=demo-project' '--region=global' '--branch=$branch'" <<<"$output" || return
  done
  test ! -e "$HOME/called-my"
  test ! -e "$HOME/dotfiles/my"
}

@test "gcp returns the exit code of the task" {
  printf '#!/bin/sh\nexit 7\n' >"$HOME/dotfiles/gcp/run.sh"
  run -7 --separate-stderr "$gcp" gke
}

@test "gcp does not run a task of the whole repository" {
  run ! "$gcp" sync
  [[ $output != *ran-sync* ]]
}

@test "gcp without a task lists the tasks of gcp only" {
  run -0 --separate-stderr "$gcp"
  names=$(awk '{print $1}' <<<"$output")
  grep -Fxq sql-mysql <<<"$names"
  run ! grep -Fxq sync <<<"$names"
}
