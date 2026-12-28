#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  cleanup="$BATS_TEST_DIRNAME/../../scripts/ci/delete-closed-pr-branch.sh"
  cd -- "$BATS_TEST_TMPDIR" || return
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1 GIT_ALLOW_PROTOCOL=file
  git init -q -b master
  git config user.name test
  git config user.email test@example.com
  git commit -q --allow-empty -m first
  for branch in dependabot/update unmerged moved fork open base; do
    git branch "$branch"
  done
  git switch -q moved
  git commit -q --allow-empty -m later
  git switch -q master
  git clone -q --bare . origin.git
  git config url."$PWD/origin.git".insteadOf https://github.com/her0e1c1/dotfiles.git

  jq -Rn --arg oid "$(git rev-parse HEAD)" '[inputs | split(" ") |
    {number: .[0], headRefName: .[1], headRefOid: $oid, state: .[2], isCrossRepository: (.[1] == "fork")}]' >closed.json <<'PRS'
8 dependabot/update MERGED
7 unmerged CLOSED
6 moved MERGED
5 fork MERGED
4 open MERGED
3 base MERGED
2 master MERGED
1 dependabot/update MERGED
PRS
  echo '[{"headRefName":"open","baseRefName":"base"}]' >open.json
  export PATH="$PWD:$PATH"
  cat >gh <<'SH'
#!/usr/bin/env bash
set -eu
case " $* " in
  *' --author '*) exit 1 ;;
  *' --state open '*) jq -r "${!#}" open.json ;;
  *' --state closed '*)
    if [[ $* == *'is:unmerged'* ]]; then
      jq 'map(select(.state == "CLOSED"))' closed.json | jq -r "${!#}"
    else
      jq -r "${!#}" closed.json
    fi ;;
  *) exit 1 ;;
esac
SH
  chmod +x gh
}

remote_refs() {
  git -C origin.git for-each-ref --format='%(refname:short) %(objectname)' refs/heads
}

@test "preview lists merged and unmerged PR branches once without deleting them" {
  local before
  before=$(remote_refs)
  run -0 "$cleanup"
  [[ ${#lines[@]} == 2 ]]
  [[ $output == *"dependabot/update"* && $output == *"unmerged"* ]]
  [[ $(remote_refs) == "$before" ]]
}

@test "apply keeps changed branches, fork names, open PR heads and bases, and master" {
  local kept
  kept=$(remote_refs | grep -Ev '^(dependabot/update|unmerged) ')
  run -0 "$cleanup" --apply
  [[ $(remote_refs) == "$kept" ]]
}

@test "apply stops before deleting any branch when the open PR list reaches its limit" {
  local before
  before=$(remote_refs)
  jq -n '[range(1000) | {headRefName: "topic-\(.)", baseRefName: "master"}]' >open.json
  run ! "$cleanup" --apply
  [[ $output == *"open PR limit"* ]]
  [[ $(remote_refs) == "$before" ]]
}
