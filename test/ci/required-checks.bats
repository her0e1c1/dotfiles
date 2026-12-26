#!/usr/bin/env bats

# Test that setup.sh and check-required-checks.sh both use scripts/ci/required-checks.json. A stub
# stands in for gh, so no test reads or changes the real repository settings. Also test that every
# check in the list reports on every pull request.

setup() {
  cp -R -- "$BATS_TEST_DIRNAME/../../scripts/ci" "$BATS_TEST_TMPDIR/ci"
  cd -- "$BATS_TEST_TMPDIR" || return
  echo '[{ "context": "test" }, { "context": "build" }, { "context": "lint" }]' >ci/required-checks.json

  mkdir bin
  export PATH="$BATS_TEST_TMPDIR/bin:$PATH"
  # Without the stub, setup.sh would change the real settings. This token makes that fail.
  export GH_TOKEN=invalid
}

# Replace gh with the shell code on stdin.
stub_gh() {
  { echo '#!/usr/bin/env bash' && cat; } >bin/gh
  chmod +x bin/gh
}

# Make GitHub require the checks given as arguments on master.
require_on_github() {
  jq -n '[
    { type: "deletion" },
    { type: "required_status_checks",
      parameters: { required_status_checks: [$ARGS.positional[] | { context: . }] } }
  ]' --args "$@" >rules.json
  stub_gh <<<'[[ $* == "api repos/{owner}/{repo}/rules/branches/master" ]] && cat rules.json'
}

@test "the comparison passes when GitHub requires the same checks in another order" {
  require_on_github lint test build
  run ci/check-required-checks.sh
  [[ $status -eq 0 ]]
}

@test "the comparison names a check that GitHub does not require" {
  require_on_github build test
  run ci/check-required-checks.sh
  [[ $status -ne 0 ]]
  [[ $(grep -E '^[-+][a-z]' <<<"$output") == -lint ]]
}

@test "the comparison names a check that only GitHub requires" {
  require_on_github build lint old test
  run ci/check-required-checks.sh
  [[ $status -ne 0 ]]
  [[ $(grep -E '^[-+][a-z]' <<<"$output") == +old ]]
}

@test "the comparison fails when the GitHub API fails" {
  # The body matches the list, so only the exit status shows the failure.
  require_on_github build lint test
  echo 'exit 1' >>bin/gh
  run ci/check-required-checks.sh
  [[ $status -ne 0 ]]
}

@test "the comparison fails when the list is not valid JSON" {
  require_on_github build lint test
  echo '[' >ci/required-checks.json
  run ci/check-required-checks.sh
  [[ $status -ne 0 ]]
}

@test "ci-setup requires the checks in the list" {
  # Print true for every request, so setup.sh finds each ruleset, key, and secret already there.
  stub_gh <<'SH'
if [[ $* == *'--input -'* ]]; then jq -c . >>payloads; else echo true; fi
SH
  run ci/setup.sh
  [[ $status -eq 0 ]]
  run jq -r 'select(.name? == "required-checks")
    | .rules[].parameters.required_status_checks[].context' payloads
  [[ $output == $'test\nbuild\nlint' ]]
}

@test "every required check reports on every pull request" {
  # GitHub waits forever for a required check whose workflow a paths filter skipped.
  cd -- "$BATS_TEST_DIRNAME/../.." || return
  for check in $(jq -r '.[].context' scripts/ci/required-checks.json); do
    workflows=$(grep -lx -- "  $check:" .github/workflows/*)
    for workflow in $workflows; do
      echo "$check in $workflow"
      trigger=$(awk '/^  [a-z]/ { on = /^  pull_request:/ } on' "$workflow")
      grep -q pull_request <<<"$trigger"
      if grep paths <<<"$trigger"; then return 1; fi
    done
  done
}
