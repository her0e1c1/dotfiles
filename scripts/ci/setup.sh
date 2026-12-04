#!/usr/bin/env bash

# Apply the GitHub repository settings that the workflows depend on. Safe to rerun.
# Needs a gh login with admin access to the repository.

set -euo pipefail

ruleset_name="required-checks"
key_title="auto-fix"
secret_name="AUTO_FIX_DEPLOY_KEY"

# Without required checks, `gh pr merge --auto` merges a Dependabot PR before CI finishes, so
# create them before allowing auto-merge. Role 5 is the repository admin, who can still push to
# the default branch directly.
ruleset_id=$(gh api 'repos/{owner}/{repo}/rulesets' \
  --jq ".[] | select(.name == \"$ruleset_name\") | .id")
if [[ -n $ruleset_id ]]; then
  method=PUT path="repos/{owner}/{repo}/rulesets/$ruleset_id"
else
  method=POST path='repos/{owner}/{repo}/rulesets'
fi
gh api --method "$method" "$path" --input - >/dev/null <<JSON
{
  "name": "$ruleset_name",
  "target": "branch",
  "enforcement": "active",
  "conditions": { "ref_name": { "include": ["~DEFAULT_BRANCH"], "exclude": [] } },
  "bypass_actors": [{ "actor_id": 5, "actor_type": "RepositoryRole", "bypass_mode": "always" }],
  "rules": [
    {
      "type": "required_status_checks",
      "parameters": {
        "strict_required_status_checks_policy": false,
        "required_status_checks": [{ "context": "check" }, { "context": "load-modules" }]
      }
    }
  ]
}
JSON
echo "applied: ruleset $ruleset_name"

gh api --method PATCH 'repos/{owner}/{repo}' -F allow_auto_merge=true >/dev/null
echo "applied: allow auto-merge"

# A tag can be moved to malicious code, so refuse actions that are not pinned to a commit SHA.
gh api --method PUT 'repos/{owner}/{repo}/actions/permissions' \
  -F enabled=true -f allowed_actions=all -F sha_pinning_required=true
echo "applied: require actions pinned to a commit SHA"

# The mise.lock workflow opens its pull request with GITHUB_TOKEN, which needs this setting.
gh api --method PUT 'repos/{owner}/{repo}/actions/permissions/workflow' \
  -F can_approve_pull_request_reviews=true
echo "applied: allow GitHub Actions to create pull requests"

key_id=$(gh api 'repos/{owner}/{repo}/keys' --jq ".[] | select(.title == \"$key_title\") | .id")
has_secret=$(gh secret list --json name --jq ".[] | select(.name == \"$secret_name\") | .name")
if [[ -n $key_id && -n $has_secret ]]; then
  echo "skipped: deploy key $key_title and secret $secret_name already exist"
  exit 0
fi

# Half a pair is useless because the private key cannot be read back, so replace it.
if [[ -n $key_id ]]; then
  gh repo deploy-key delete "$key_id"
fi
key_dir=$(mktemp -d)
trap 'rm -rf "$key_dir"' EXIT
ssh-keygen -q -t ed25519 -N '' -C "$key_title" -f "$key_dir/key"
gh repo deploy-key add "$key_dir/key.pub" --title "$key_title" --allow-write
gh secret set "$secret_name" <"$key_dir/key"
echo "created: deploy key $key_title and secret $secret_name"
