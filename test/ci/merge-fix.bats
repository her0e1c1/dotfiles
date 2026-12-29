#!/usr/bin/env bats

setup() {
  gate="$BATS_TEST_DIRNAME/../../scripts/ci/merge-fix.py"
  cd -- "$BATS_TEST_TMPDIR" || return
  export GITHUB_REPOSITORY=owner/repo GITHUB_OUTPUT="$PWD/candidate" GITHUB_EVENT_PATH="$PWD/event"
  export GH_TOKEN=stub GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE CANDIDATE
  mkdir -p bin my test/my home/.config/shell
  export PATH="$PWD/bin:$PATH"
  git init -q
  git config user.email ci@example.com
  git config user.name CI
  echo original >my/replace.go
  echo helper >my/helper.go
  printf '%s\n' '@test "existing" {' '  true' '}' >test/my/replace.bats
  echo shell >home/.config/shell/profile
  git add my home test
  git commit -qm base
  GITHUB_SHA=$(git rev-parse HEAD)
  export GITHUB_SHA
  echo '{"workflow_run":{"head_branch":"topic","check_suite_id":20}}' >event
  jq -n '[{number:5, title:"fix(my): replace", state:"OPEN", isDraft:false,
    author:{login:"owner"}, isCrossRepository:false, baseRefName:"master",
    baseRefOid:env.GITHUB_SHA, mergeStateStatus:"CLEAN", labels:[],
    reviewDecision:null,latestReviews:[],reviewRequests:[]}]' >pr.json
  cat >bin/gh <<'SH'
#!/usr/bin/env bash
set -eu
case "$*" in
  "pr list "*) cat pr.json ;;
  *"/commits/$PR_HEAD/check-runs?"*) cat checks ;;
  *"/pulls/5/artifacts?commit_oid=$PR_HEAD"*) cat artifacts ;;
  *"/pulls/5/merge --method PUT -f merge_method=squash -f sha=$PR_HEAD")
    echo "$*" >merged
    echo '{"merged":true}' ;;
  *) echo "Unexpected call: $*" >&2; exit 1 ;;
esac
SH
  chmod +x bin/gh
}

update() {
  jq "$2" "$1" >changed
  mv changed "$1"
}

change() {
  git add -- my home test "$@"
  git commit -qm change
  PR_HEAD=$(git rev-parse HEAD)
  export PR_HEAD
  update pr.json '.[0].headRefOid = env.PR_HEAD'
  jq -n '["Background","Overview","Before and after","Verification"]
    | map({name:., commit_oid:env.PR_HEAD, type:"embedded_html"})' >artifacts
  jq -n '["check","load-modules","wsl","mise","zizmor","gcloud","pr-artifacts","fix","regression"]
    | to_entries | map({name:.value, id:.key, app:{slug:"github-actions"},
      pull_requests:[{number:5,base:{sha:env.GITHUB_SHA},head:{sha:env.PR_HEAD}}],
      status:"completed", conclusion:"success", check_suite:{id:20}, completed_at:"2026-01-01T00:00:00Z"})
    | {total_count:length, check_runs:.}' >checks
}

add_test() {
  printf '%s\n' '@test "regression" {' '  grep -qx fixed my/replace.go' '}' >>test/my/replace.bats
}

fix() {
  echo fixed >my/replace.go
  add_test
  change
}

inspect() {
  python3 "$gate" inspect
  grep -Fxq "candidate=repos/owner/repo/pulls/5@$PR_HEAD" candidate
  CANDIDATE=$(cut -d= -f2 candidate)
  export CANDIDATE
}

expect_manual() {
  python3 "$gate" inspect
  [[ ! -f candidate && ! -f merged ]]
}

@test "a proven fix squashes exactly the inspected commit through GitHub" {
  fix
  inspect
  python3 "$gate" merge
  [[ -f merged ]]
}

@test "an unscoped fix with a new Go test can qualify" {
  echo fixed >my/replace.go
  echo regression >my/replace_test.go
  change
  update pr.json '.[0].title="fix: replace"'
  inspect
}

@test "a shell fix needs tests in the shell suite" {
  echo fixed >home/.config/shell/profile
  add_test
  change
  expect_manual
  git restore --source="$GITHUB_SHA" test/my/replace.bats
  mkdir test/shell
  echo regression >test/shell/editor.bats
  change
  inspect
}

@test "a regression cannot authorize a refactor, UI improvement, feature or breaking change" {
  fix
  for title in 'refactor(my): extract' 'feat(nvim): shortcut' 'fix(my)!: break' 'fix:' 'fixup: typo'; do
    jq --arg title "$title" '.[0].title=$title' pr.json >changed
    mv changed pr.json
    expect_manual
  done
}

@test "a fix needs related tests without weakening existing coverage" {
  echo fixed >my/replace.go
  change
  expect_manual
  echo regression >test/my/other.bats
  change
  expect_manual
  git rm -q test/my/other.bats
  echo changed >test/my/replace.bats
  change
  expect_manual
  printf '%s\n' '@test "existing" {' '  skip' '  true' '}' >test/my/replace.bats
  add_test
  change
  expect_manual
}

@test "test-only changes and multi-file implementations stay manual" {
  add_test
  change
  expect_manual
  echo fixed >my/replace.go
  echo changed >my/helper.go
  change
  expect_manual
}

@test "ineligible PRs cannot qualify or use an earlier decision" {
  fix
  cp pr.json eligible
  for field in 'isDraft=true' 'state="CLOSED"' 'author.login="someone"' 'isCrossRepository=true' \
    'baseRefName="other"' 'baseRefOid="other"' 'headRefOid="other"' 'mergeStateStatus="BLOCKED"' \
    'reviewRequests=[{}]' 'latestReviews=[{state:"CHANGES_REQUESTED"}]' 'labels=[{name:"do-not-merge"}]' \
    'title="refactor: extract"' 'reviewDecision="REVIEW_REQUIRED"'; do
    jq ".[0].$field" eligible >pr.json
    expect_manual
    CANDIDATE="repos/owner/repo/pulls/5@$PR_HEAD" python3 "$gate" merge
    [[ ! -f merged ]]
  done
}

@test "regression proof is mandatory and belongs to the same run, PR, base and head" {
  fix
  cp checks green
  for edit in 'del(.check_runs[-1]) | .total_count -= 1' '.check_runs[-1].conclusion="skipped"' \
    '.check_runs[0].check_suite.id=40' '.check_runs[-1].pull_requests[0].number=6' \
    '.check_runs[-1].pull_requests[0].base.sha="old"' '.check_runs[-1].pull_requests[0].head.sha="old"'; do
    jq "$edit" green >checks
    expect_manual
  done
}

@test "required checks, Auto-fix, artifacts and regression must still pass immediately before merge" {
  fix
  inspect
  cp checks green
  for edit in 'del(.check_runs[0]) | .total_count -= 1' '.check_runs[1].conclusion="failure"' \
    '.check_runs[2].status="in_progress"' '.check_runs[3].app.slug="other"' \
    '.check_runs[6].conclusion="skipped"' '.check_runs[7].conclusion="cancelled"' \
    '.total_count += 1' '.check_runs[-1].conclusion="skipped"' \
    '.check_runs += [(.check_runs[-1] | .id=30 | .conclusion="failure")] | .total_count += 1'; do
    jq "$edit" green >checks
    python3 "$gate" merge
    [[ ! -f merged ]]
  done
}

@test "only the last successful workflow may start a merge" {
  fix
  update checks '.check_runs[1].check_suite.id=40 | .check_runs[1].completed_at="2026-01-02T00:00:00Z"'
  expect_manual
  update event '.workflow_run.check_suite_id=40'
  inspect
}

@test "a candidate cannot authorize another PR or a later push" {
  fix
  inspect
  run env CANDIDATE="repos/owner/repo/pulls/6@$PR_HEAD" python3 "$gate" merge
  [[ $status != 0 && ! -f merged ]]
  echo another >>my/replace.go
  change
  run python3 "$gate" merge
  [[ $status != 0 && ! -f merged ]]
}

@test "all four HTML artifacts must still cover the tested commit" {
  fix
  cp artifacts current
  for edit in 'del(.[0])' '.[1].type="generic"' '.[3].commit_oid="old"'; do
    jq "$edit" current >artifacts
    expect_manual
  done
  cp current artifacts
  inspect
  update artifacts 'del(.[2])'
  python3 "$gate" merge
  [[ ! -f merged ]]
}

@test "auth, cloud, and destructive operations stay manual even with a regression" {
  add_test
  for operation in 'os.RemoveAll(name)' 'purgeWorktrees(ctx)' 'getCredentials()' 'gcloud' 'sudo'; do
    echo "$operation" >my/replace.go
    change
    expect_manual
  done
}

@test "file deletion, added modules, symlinks and workflow edits stay manual" {
  add_test
  git rm -q my/replace.go
  change
  expect_manual
  ln -s helper.go my/replace.go
  change
  expect_manual
  git restore --source="$GITHUB_SHA" my/replace.go test/my/replace.bats
  echo new >my/extra.go
  echo regression >my/extra_test.go
  change
  expect_manual
  git rm -q my/extra.go my/extra_test.go
  mkdir -p .github/workflows
  echo workflow >.github/workflows/ci.yaml
  add_test
  change .github
  expect_manual
}
