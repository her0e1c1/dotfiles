#!/usr/bin/env bash
# Preview a deletion with gcloud storage. With --execute, delete after a typed confirmation.
set -euo pipefail

die() {
  echo "$1" >&2
  exit 1
}

mode=$1 target=$2 uri=$3 execute=${4:-}
project=${CLOUDSDK_CORE_PROJECT:?The target has no project ID.}

# A wildcard or a generation would select more, or other, objects than the URI names.
[[ $uri != *[*?#[]* ]] || die "Specify a literal URI without wildcards or a generation."
case $mode in
object) pattern='^gs://[^/]+/.*[^/]$' list=(objects describe "$uri" '--format=value(storage_url)') remove=(rm "$uri") ;;
prefix) pattern='^gs://[^/]+/[^/].*/$' list=(ls "$uri**") remove=(rm "$uri**") ;;
bucket) pattern='^gs://[^/]+/?$' list=(ls --all-versions --recursive "$uri") remove=(rm --recursive "$uri") ;;
*) die "Unknown mode: $mode" ;;
esac
[[ $uri =~ $pattern ]] || die "gcs-$mode does not accept $uri"
[[ -z $execute || $target == @(dev|stg|staging) ]] || die "--execute requires a target named dev, stg or staging."

# Without this check, a dev target could delete from any other project that the account can reach.
bucket=${uri#gs://}
owner=$(gcloud storage buckets describe "gs://${bucket%%/*}" --raw '--format=value(projectNumber)')
[[ $owner == "$(gcloud projects describe "$project" '--format=value(projectNumber)')" ]] ||
  die "The bucket of $uri does not belong to project $project."

gcloud storage "${list[@]}"
echo "Target: $target   Project: $project   Account: $(gcloud config get-value account)"
if [[ -z $execute ]]; then
  echo "Dry run. Nothing deleted."
  exit
fi

[[ -t 0 && -t 1 ]] || die "--execute requires an interactive terminal."
echo "Deletion may be permanent and includes objects added after this listing. A failure stops the batch without rollback."
read -rp "Type the project ID: " typed_project
read -rp "Type the full gs:// URI: " typed_uri
[[ $typed_project == "$project" && $typed_uri == "$uri" ]] || die "Confirmation did not match. Nothing deleted."
gcloud storage "${remove[@]}"
