#!/usr/bin/env bats

setup() {
  review="$BATS_TEST_DIRNAME/../../scripts/ci/review-merge.py"
  cd -- "$BATS_TEST_TMPDIR" || return
  export GITHUB_REPOSITORY=owner/repo GITHUB_OUTPUT="$PWD/output" GITHUB_EVENT_PATH="$PWD/event"
  export OPENAI_API_KEY=stub GH_TOKEN=stub GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  unset GIT_DIR GIT_WORK_TREE APPROVED
  mkdir -p bin my docs/cheatsheets test/my
  export PATH="$PWD/bin:$PATH"
  git init -q
  git config user.email ci@example.com
  git config user.name CI
  echo original >my/replace.go
  echo helper >my/helper.go
  echo existing >test/my/existing.bats
  for tool in nvim tmux shell-cli; do
    echo bindings >"docs/cheatsheets/$tool.md"
  done
  git add my docs test
  git commit -qm base
  GITHUB_SHA=$(git rev-parse HEAD)
  export GITHUB_SHA
  echo '{"workflow_run":{"head_branch":"topic","check_suite_id":20}}' >event
  jq -n --arg base "$GITHUB_SHA" '[{number: 5, title: "refactor(my): extract function",
    state:"OPEN", isDraft:false, author:{login:"owner"}, isCrossRepository:false,
    baseRefName:"master",baseRefOid:$base,mergeStateStatus:"CLEAN",labels:[],
    reviewDecision:null,latestReviews:[],reviewRequests:[]}]' >pr.json
  jq -n '["check","load-modules","wsl","mise","zizmor","gcloud","pr-artifacts","fix"]
    | to_entries | map({name:.value, id:.key, app:{slug:"github-actions"},
      status:"completed", conclusion:"success", check_suite:{id:20}, completed_at:"2026-01-01T00:00:00Z"})
    | {total_count:length, check_runs:.}' >checks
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
  cat >bin/curl <<'SH'
#!/usr/bin/env bash
cat >request
cat response
SH
  chmod +x bin/*
}

change() {
  git add -- "$@"
  git commit -qm change
  PR_HEAD=$(git rev-parse HEAD)
  export PR_HEAD
  update pr.json '.[0].headRefOid = env.PR_HEAD'
  jq -n '["Background","Overview","Before and after","Verification"]
    | map({name:., commit_oid:env.PR_HEAD, type:"embedded_html",body:"<style>test</style>"})' >artifacts
}

update() {
  jq "$2" "$1" >changed
  mv changed "$1"
}

decision() {
  jq -n --arg category "$1" --argjson approved "${2:-true}" '{
    status:"completed", output:[{type:"message",role:"assistant",content:[{
      type:"output_text",text:({$category,$approved,reason:"Covered"}|tojson)
    }]}]}' >response
}

review_and_merge() {
  python3 "$review" review
  grep -Fxq "approved=repos/owner/repo/pulls/5@$PR_HEAD:$1" output
  APPROVED=$(cut -d= -f2 output) python3 "$review" merge
  [[ -f merged ]]
}

@test "a reviewed refactor merges exactly its head with squash and sends the actual patch" {
  echo extracted >my/replace.go
  git rm -q my/helper.go
  change my
  decision refactor
  review_and_merge refactor
  jq -e '.store==false and (.input | fromjson | .diff | contains("+extracted"))' request
}

@test "a UI improvement is eligible for editor, multiplexer and shell configuration" {
  mkdir -p neovim/nvim home
  echo keymap >neovim/nvim/init.lua
  echo binding >home/.tmux.conf
  echo shortcut >home/.inputrc
  change neovim home
  decision usability
  review_and_merge usability
  jq -e '.input | fromjson | .existing_bindings.nvim == "bindings\n"' request
}

@test "a refactor cannot remove assertions from an existing test" {
  echo extracted >my/replace.go
  echo true >test/my/existing.bats
  change my test
  decision refactor
  python3 "$review" review
  [[ ! -f request && ! -f output ]]
}

@test "a fix needs a new regression observed by CI on both versions" {
  echo fixed >my/replace.go
  mkdir -p test/my
  echo regression >test/my/replace.bats
  change my test
  update pr.json '.[0].title="fix(my): replace"'
  decision fix
  python3 "$review" review
  [[ ! -f request && ! -f output ]]
  update checks '.check_runs += [(.check_runs[0] | .name="regression" | .id=12)] | .total_count += 1'
  review_and_merge fix
  jq -e '.input | fromjson | .regression_confirmed_by_ci' request
}

@test "the model cannot approve an unsupported category, a fix without proof or UI outside its paths" {
  echo extracted >my/replace.go
  change my
  for category in manual feature fix usability; do
    decision "$category"
    python3 "$review" review
    [[ -f request && ! -f output ]]
  done
  decision refactor false
  python3 "$review" review
  [[ ! -f output ]]
}

@test "refusal, truncated output, invalid booleans and unavailable review cannot approve" {
  echo extracted >my/replace.go
  change my
  decision refactor
  update response '.status="incomplete"'
  run python3 "$review" review
  [[ $status != 0 && ! -f output ]]
  decision refactor
  update response '.output[0].content[0].type="refusal"'
  run python3 "$review" review
  [[ $status != 0 && ! -f output ]]
  decision refactor '"true"'
  python3 "$review" review
  [[ ! -f output ]]
  unset OPENAI_API_KEY
  run python3 "$review" review
  [[ $status != 0 && ! -f output ]]
}

@test "ineligible PRs cannot request a review or use an earlier approval" {
  echo extracted >my/replace.go
  change my
  decision refactor
  cp pr.json eligible
  for field in 'isDraft=true' 'state="CLOSED"' 'author.login="someone"' 'isCrossRepository=true' \
    'baseRefName="other"' 'baseRefOid="other"' 'headRefOid="other"' 'mergeStateStatus="BLOCKED"' \
    'reviewRequests=[{}]' 'latestReviews=[{state:"CHANGES_REQUESTED"}]' 'labels=[{name:"do-not-merge"}]'; do
    jq ".[0].$field" eligible >pr.json
    python3 "$review" review
    APPROVED="repos/owner/repo/pulls/5@$PR_HEAD:refactor" python3 "$review" merge
    [[ ! -f request && ! -f merged ]]
  done
}

@test "all required checks must succeed on GitHub Actions again just before merging" {
  echo extracted >my/replace.go
  change my
  decision refactor
  python3 "$review" review
  APPROVED=$(cut -d= -f2 output)
  export APPROVED
  cp checks green
  for change in 'del(.check_runs[0]) | .total_count -= 1' '.check_runs[1].conclusion="failure"' \
    '.check_runs[2].status="in_progress"' '.check_runs[3].app.slug="other"' \
    '.check_runs[6].conclusion="skipped"' '.check_runs[7].conclusion="cancelled"' \
    '.total_count += 1' '.check_runs[7].check_suite.id=40'; do
    jq "$change" green >checks
    python3 "$review" merge
    [[ ! -f merged ]]
  done
  cp green checks
  update checks '.check_runs += [(.check_runs[6] | .id=30 | .conclusion="failure")] | .total_count += 1'
  python3 "$review" merge
  [[ ! -f merged ]]
}

@test "review of one commit never authorizes the next push or another PR" {
  echo extracted >my/replace.go
  change my
  decision refactor
  python3 "$review" review
  APPROVED=$(cut -d= -f2 output)
  export APPROVED
  update pr.json '.[0].number=6'
  run python3 "$review" merge
  [[ $status != 0 && ! -f merged ]]
  update pr.json '.[0].number=5'
  echo another >>my/replace.go
  change my
  run python3 "$review" merge
  [[ $status != 0 && ! -f merged ]]
}

@test "stale verification is rejected before contacting the model" {
  echo extracted >my/replace.go
  change my
  decision refactor
  update artifacts '.[3].commit_oid="old"'
  python3 "$review" review
  [[ ! -f request && ! -f output ]]
}

@test "a sensitive operation, symlink, workflow or destructive change overrides a harmless title" {
  decision refactor
  echo 'os.RemoveAll(name)' >my/replace.go
  change my
  python3 "$review" review
  [[ ! -f request ]]
  echo extracted >my/replace.go
  ln -s replace.go my/link.go
  change my
  python3 "$review" review
  [[ ! -f request ]]
  unlink my/link.go
  mkdir -p .github/workflows
  echo workflow >.github/workflows/ci.yaml
  change my .github
  python3 "$review" review
  [[ ! -f request ]]
  echo extracted >my/other.go
  git rm -q .github/workflows/ci.yaml my/replace.go
  change my
  python3 "$review" review
  [[ ! -f request && ! -f output ]]
}
