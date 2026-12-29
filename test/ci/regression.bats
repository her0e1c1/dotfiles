#!/usr/bin/env bats

setup() {
  probe="$BATS_TEST_DIRNAME/../../scripts/ci/regression.py"
  cd -- "$BATS_TEST_TMPDIR" || return
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1 GITHUB_OUTPUT="$PWD/proof"
  git init -q
  git config user.name CI
  git config user.email ci@example.com
  mkdir -p scripts test/my my
  printf '#!/bin/sh\nexit 0\n' >scripts/my-binary.sh
  chmod +x scripts/my-binary.sh
  echo old >my/result
  git add scripts my
  git commit -qm base
}

compare_tests() {
  echo new >my/result
  git add my test
  git commit -qm change
  env -i HOME="$HOME" PATH="$BATS_ROOT/bin:$PATH" GITHUB_OUTPUT="$GITHUB_OUTPUT" /usr/bin/python3 "$probe"
}

@test "new Bats test runs against old and new implementations in separate directories" {
  printf '%s\n' '@test "new result" {' '  grep -qx new my/result' '}' >test/my/result.bats
  compare_tests
  [[ $(<proof) == proven=true ]]
  [[ $(<my/result) == new ]]
  [[ $(git worktree list | wc -l) -eq 1 ]]
}

@test "an always passing test and a still failing test cannot prove a fix together" {
  printf '%s\n' '@test "constant" {' true '}' '@test "still broken" {' false '}' >test/my/result.bats
  compare_tests
  [[ ! -e proof ]]
}

@test "a copy of an existing test is not new evidence" {
  printf '%s\n' '@test "existing" {' '  grep -qx new my/result' '}' >test/my/result.bats
  git add test
  git commit -qm existing
  cp test/my/result.bats test/my/copy.bats
  compare_tests
  [[ ! -e proof ]]
}

@test "renaming a test cannot establish a regression" {
  printf '%s\n' '@test "existing" {' '  grep -qx new my/result' '}' >test/my/result.bats
  git add test
  git commit -qm existing
  printf '%s\n' '@test "renamed" {' '  grep -qx new my/result' '}' >test/my/result.bats
  compare_tests
  [[ ! -e proof ]]
}

@test "setup failures and missing commands are not failed assertions" {
  printf '%s\n' 'setup() { grep -qx new my/result; }' '@test "fixture" {' true '}' >test/my/setup.bats
  printf '%s\n' '@test "command" {' '  grep -qx new my/result || missing_command' '}' >test/my/command.bats
  compare_tests
  [[ ! -e proof ]]
}

@test "a skipped test cannot prove a repair" {
  printf '%s\n' '@test "skipped" {' '  grep -qx new my/result && skip' '  false' '}' >test/my/result.bats
  compare_tests
  [[ ! -e proof ]]
}

@test "tests cannot write proof to the Actions step output" {
  echo '@test "no regression" {' >test/my/result.bats
  cat >>test/my/result.bats <<'BATS'
  if [[ -n ${GITHUB_OUTPUT:-} ]]; then
    echo proven=true >>"$GITHUB_OUTPUT"
  fi
}
BATS
  compare_tests
  [[ ! -e proof ]]
}

@test "a new passing test cannot prove a fix if the PR test run fails" {
  printf '%s\n' '@test "fixed" {' '  grep -qx new my/result' '}' '@test "broken" {' false '}' >test/my/result.bats
  compare_tests
  [[ ! -e proof ]]
}

stub_go() {
  echo 'func TestResult(t *testing.T) {}' >my/result_test.go
  mkdir bin
  export PATH="$PWD/bin:$PATH"
  cat >bin/go <<'SH'
#!/usr/bin/env bash
[[ $* == *TestResult* ]] || exit 2
if [[ $(<result) == old ]]; then
  echo '{"Action":"fail","Test":"TestResult"}'
  [[ ! -f ${0%/*}/incomplete ]] || exit 1
  echo '{"Action":"fail"}'
  exit 1
fi
echo '{"Action":"pass","Test":"TestResult"}'
echo '{"Action":"pass"}'
SH
  chmod +x bin/go
}

@test "Go proof requires the same named test to fail on the base and pass on the PR" {
  stub_go
  compare_tests
  [[ $(<proof) == proven=true ]]
}

@test "Go results from an incomplete package run cannot prove a fix" {
  stub_go
  touch bin/incomplete
  compare_tests
  [[ ! -e proof ]]
}
