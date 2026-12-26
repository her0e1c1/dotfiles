#!/usr/bin/env bats

# Test whether the pull request that scripts/ci/bump-pr.sh leaves waits for a person. Stubs stand
# in for git and gh, so no test reads or changes a real repository. The gh stub keeps the pull
# request in pr.json. Without that file, no pull request is open.

setup() {
  bump_pr="$BATS_TEST_DIRNAME/../../scripts/ci/bump-pr.sh"
  cd -- "$BATS_TEST_TMPDIR" || return
  mkdir bin
  export PATH="$BATS_TEST_TMPDIR/bin:$PATH"

  # The files always differ. Record whether auto-merge is on when a commit reaches GitHub.
  cat >bin/git <<'SH'
#!/usr/bin/env bash
case $1 in
  diff) exit 1 ;;
  push) [[ ! -f pr.json ]] || jq '.autoMergeRequest != null' pr.json >auto-merge-at-push ;;
esac
SH
  cat >bin/gh <<'SH'
#!/usr/bin/env bash
set -eu
# Print the value of the option $1 in the other arguments.
option() { local name=$1; shift; while [[ $1 != "$name" ]]; do shift; done; echo "$2"; }
update() { jq "$@" pr.json >new.json; mv new.json pr.json; }
case "$1 $2" in
  "pr list") if [[ -f pr.json ]]; then jq -s . pr.json; else echo '[]'; fi |
    jq -r "$(option --jq "$@") | if . == null then \"\" else . end" ;;
  "pr view") [[ -z ${VIEW_FAILS:-} ]] || exit 1; jq -r "$(option --jq "$@")" pr.json ;;
  "pr create") jq -n --arg body "$(option --body "$@")" \
    '{ url: "PR", $body, autoMergeRequest: null }' >pr.json; echo PR ;;
  "pr edit") update --arg body "$(option --body "$@")" '.body = $body' ;;
  "pr merge")
    case " $* " in
      *' --auto '*) update '.autoMergeRequest = {}' ;;
      *' --disable-auto '*)
        jq -e '.autoMergeRequest != null' pr.json >/dev/null || { echo 'auto-merge is not on' >&2; exit 1; }
        update '.autoMergeRequest = null' ;;
      *) echo "unexpected merge: $*" >&2; exit 2 ;;
    esac ;;
  *) echo "unexpected gh call: $*" >&2; exit 2 ;;
esac
SH
  chmod +x bin/git bin/gh
}

weekly() {
  "$bump_pr" mise-lock-update title 'At least 7d old.' mise.lock
}

forced() {
  NO_AUTO_MERGE=true "$bump_pr" mise-lock-update title 'At least 0d old.' mise.lock
}

merges_automatically() {
  jq -e '.autoMergeRequest != null and (.body | contains("7d") and (contains("by hand") | not))' pr.json
}

waits_for_a_person() {
  jq -e '.autoMergeRequest == null and (.body | contains("0d") and contains("by hand"))' pr.json
}

@test "a weekly run opens a pull request that merges automatically" {
  weekly
  merges_automatically
}

@test "a weekly run updates its own pull request and keeps auto-merge on" {
  weekly
  weekly
  merges_automatically
}

@test "a forced run opens a pull request that waits for a person" {
  forced
  waits_for_a_person
}

@test "a forced run turns off the auto-merge of a weekly pull request before it pushes" {
  weekly
  forced
  waits_for_a_person
  [[ $(<auto-merge-at-push) == false ]]
}

@test "a forced run does not push when it cannot tell whether auto-merge is on" {
  weekly
  rm -f auto-merge-at-push
  VIEW_FAILS=true run forced
  [[ $status -ne 0 && ! -e auto-merge-at-push ]]
}

@test "a forced run updates the pull request of an earlier forced run" {
  forced
  forced
  waits_for_a_person
}

@test "a weekly run takes over a forced pull request and turns auto-merge on" {
  forced
  weekly
  merges_automatically
}
