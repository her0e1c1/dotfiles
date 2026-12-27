#!/usr/bin/env bash
set -euo pipefail

if (($# < 2)); then
  echo 'Usage: target-env.sh TARGET COMMAND [ARG...]' >&2
  exit 2
fi
file=$("$(dirname "$0")/target.sh" "$1")
if [[ ! -f $file ]]; then
  echo "Missing $file. Create it with: gcp add-target $1 --project PROJECT_ID" >&2
  exit 2
fi
shift
caller=$PWD
cd "$(dirname "$0")"
json=$(yq -p toml -o json . "$file") || exit 2

# shellcheck disable=SC2016
settings='
def types: {
  project: "string", delete_enabled: "boolean", default_location: "string", cluster_name: "string",
  gke_location: "string", instance_name: "string", billing_table: "string", mysql_user: "string",
  mysql_pwd: "string", mysql_database: "string"
};
def fail($message): "\($file): \($message)\n" | halt_error(2);
def variable: if . == "project" then "GOOGLE_CLOUD_PROJECT" else ascii_upcase end;
(. // {}) as $target
| ($target | to_entries[] | select(types[.key] == null)
    | fail("unknown key \(.key). The keys are \(types | keys_unsorted | join(", ")).")),
  ($target | to_entries[] | select((.value | type) != types[.key])
    | fail("\(.key) must be a \(types[.key]).")),
  ($target | to_entries[] | select(.value | type == "string" and contains("\u0000"))
    | fail("\(.key) must not contain a NUL character.")),
  (select(($target.project // "") == "") | fail("project is required. Set it with gcp edit-target.")),
  (types | keys_unsorted[] | (variable) + (
    $target[.] | if . == null or . == false then "" elif . == true then "=ON" else "=\(.)" end
  ) + "\u0000")
'
jq -j --arg file "$file" "$settings" <<<"$json" >/dev/null
while IFS= read -r -d '' setting; do
  # shellcheck disable=SC2163
  if [[ $setting == *=* ]]; then export "$setting"; else unset "$setting"; fi
done < <(jq -j --arg file "$file" "$settings" <<<"$json")
cd "$caller"
exec "$@"
