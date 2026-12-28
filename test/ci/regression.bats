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

@test "Go proof requires the same named test to fail on the base and pass on the PR" {
  echo 'func TestResult(t *testing.T) {}' >my/result_test.go
  mkdir bin
  export PATH="$PWD/bin:$PATH"
  cat >bin/go <<'SH'
#!/usr/bin/env bash
[[ $* == *TestResult* ]] || exit 2
if [[ $(<result) == old ]]; then
  echo '{"Action":"fail","Test":"TestResult"}'
  exit 1
fi
echo '{"Action":"pass","Test":"TestResult"}'
SH
  chmod +x bin/go
  compare_tests
  [[ $(<proof) == proven=true ]]
}
