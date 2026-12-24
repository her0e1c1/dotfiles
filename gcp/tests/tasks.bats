#!/usr/bin/env bats
# mise runs on the host. The container runs every file without this tag.
# bats file_tags=host

# Check the arguments that each task passes to the launcher and to sql.sh. Stubs stand in for both,
# so no test starts a container or reaches Google Cloud.

# `run` takes an expected exit code and --separate-stderr since this version.
bats_require_minimum_version 1.5.0

setup() {
  cp -- "$BATS_TEST_DIRNAME/../mise.toml" "$BATS_TEST_TMPDIR/"
  cd -- "$BATS_TEST_TMPDIR" || return
  export MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  # Each stub prints its name and then one argument per line.
  for stub in run.sh sql.sh; do
    printf '#!/bin/sh\necho %s\nprintf "%%s\\n" "$@"\n' "$stub" >"$stub"
    chmod +x "$stub"
  done
}

expect_lines() {
  diff -u - <(echo "$output")
}

@test "sql-upgrade-check passes each option to the check as one argument" {
  run -0 --separate-stderr mise run sql-upgrade-check --target-version=8.4.0 'two words'
  expect_lines <<'EOF'
sql.sh
run
--rm
-q
mysql
bash
scripts/mysql/check-for-server-upgrade.sh
--target-version=8.4.0
two words
EOF
}
