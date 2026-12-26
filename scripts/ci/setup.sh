#!/usr/bin/env bash

set -euo pipefail

key_title="auto-fix"
secret_name="AUTO_FIX_DEPLOY_KEY"

apply_ruleset() {
  local name=$1 id method path
  id=$(gh api 'repos/{owner}/{repo}/rulesets' --jq ".[] | select(.name == \"$name\") | .id")
  if [[ -n $id ]]; then
    method=PUT path="repos/{owner}/{repo}/rulesets/$id"
  else
    method=POST path='repos/{owner}/{repo}/rulesets'
  fi
  gh api --method "$method" "$path" --input - >/dev/null
  echo "applied: ruleset $name"
}

required_checks=$(<"$(dirname -- "${BASH_SOURCE[0]}")/required-checks.json")
apply_ruleset required-checks <<JSON
{
  "name": "required-checks",
  "target": "branch",
  "enforcement": "active",
  "conditions": { "ref_name": { "include": ["~DEFAULT_BRANCH"], "exclude": [] } },
  "bypass_actors": [{ "actor_id": 5, "actor_type": "RepositoryRole", "bypass_mode": "always" }],
  "rules": [
    {
      "type": "required_status_checks",
      "parameters": {
        "strict_required_status_checks_policy": false,
        "required_status_checks": $required_checks
      }
    }
  ]
}
JSON

apply_ruleset protect-default-branch <<'JSON'
{
  "name": "protect-default-branch",
  "target": "branch",
  "enforcement": "active",
  "conditions": { "ref_name": { "include": ["~DEFAULT_BRANCH"], "exclude": [] } },
  "bypass_actors": [],
  "rules": [
    { "type": "deletion" },
    { "type": "non_fast_forward" },
    { "type": "required_linear_history" }
  ]
}
JSON

default_branch=$(gh api 'repos/{owner}/{repo}' --jq '.default_branch')
gh api --method PUT "repos/{owner}/{repo}/branches/$default_branch/protection" --input - >/dev/null <<'JSON'
{
  "required_status_checks": null,
  "enforce_admins": true,
  "required_pull_request_reviews": null,
  "restrictions": null,
  "required_conversation_resolution": true
}
JSON
echo "applied: require resolved review threads"

gh api --method PATCH 'repos/{owner}/{repo}' --input - >/dev/null <<'JSON'
{
  "allow_squash_merge": true,
  "allow_merge_commit": false,
  "allow_rebase_merge": false,
  "squash_merge_commit_title": "PR_TITLE",
  "squash_merge_commit_message": "PR_BODY",
  "allow_auto_merge": true,
  "delete_branch_on_merge": true,
  "allow_update_branch": true,
  "has_wiki": false,
  "has_projects": false
}
JSON
echo "applied: squash merge only, auto-merge, delete merged branches, no wiki or projects"

gh api --method PUT 'repos/{owner}/{repo}/actions/permissions' \
  -F enabled=true -f allowed_actions=all -F sha_pinning_required=true
sha_pinning_required=$(gh api 'repos/{owner}/{repo}/actions/permissions' --jq '.sha_pinning_required')
if [[ $sha_pinning_required != true ]]; then
  echo "error: actions/permissions has sha_pinning_required=$sha_pinning_required, expected true" >&2
  exit 1
fi
echo "applied: require actions pinned to a commit SHA"

gh api --method PUT 'repos/{owner}/{repo}/actions/permissions/workflow' \
  -f default_workflow_permissions=read -F can_approve_pull_request_reviews=true
echo "applied: read-only GITHUB_TOKEN by default, allow GitHub Actions to create pull requests"

gh api --method PUT 'repos/{owner}/{repo}/actions/permissions/fork-pr-contributor-approval' \
  -f approval_policy=all_external_contributors
echo "applied: approve workflow runs for every fork pull request"

gh api --method PUT 'repos/{owner}/{repo}/vulnerability-alerts'
gh api --method PUT 'repos/{owner}/{repo}/automated-security-fixes'
echo "applied: Dependabot alerts and security updates"

gh api --method PUT 'repos/{owner}/{repo}/private-vulnerability-reporting'
echo "applied: private vulnerability reporting"

gh api --method PATCH 'repos/{owner}/{repo}' --input - >/dev/null <<'JSON'
{
  "security_and_analysis": {
    "secret_scanning": { "status": "enabled" },
    "secret_scanning_push_protection": { "status": "enabled" }
  }
}
JSON
echo "applied: secret scanning and push protection"

key_id=$(gh api 'repos/{owner}/{repo}/keys' --jq ".[] | select(.title == \"$key_title\") | .id")
has_secret=$(gh secret list --json name --jq ".[] | select(.name == \"$secret_name\") | .name")
if [[ -n $key_id && -n $has_secret ]]; then
  echo "skipped: deploy key $key_title and secret $secret_name already exist"
  exit 0
fi

if [[ -n $key_id ]]; then
  gh repo deploy-key delete "$key_id"
fi
key_dir=$(mktemp -d)
trap 'rm -rf "$key_dir"' EXIT
ssh-keygen -q -t ed25519 -N '' -C "$key_title" -f "$key_dir/key"
gh repo deploy-key add "$key_dir/key.pub" --title "$key_title" --allow-write
gh secret set "$secret_name" <"$key_dir/key"
echo "created: deploy key $key_title and secret $secret_name"
