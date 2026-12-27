#!/usr/bin/env bash
set -euo pipefail

mode=$1 uri=$2
shift 2
source "$(dirname "$0")/guard.sh"

[[ $uri != *[*?#[]* ]] || die "Specify a literal URI without wildcards or a generation."
case $mode in
object) pattern='^gs://[^/]+/.*[^/]$' list=(objects describe "$uri" '--format=value(storage_url)') remove=(rm "$uri") ;;
prefix) pattern='^gs://[^/]+/[^/].*/$' list=(ls "$uri**") remove=(rm "$uri**") ;;
bucket) pattern='^gs://[^/]+/?$' list=(ls --all-versions --recursive "$uri") remove=(rm --recursive "$uri") ;;
*) die "Unknown mode: $mode" ;;
esac
[[ $uri =~ $pattern ]] || die "gcs-$mode does not accept $uri"

bucket=${uri#gs://}
owner=$(gcloud storage buckets describe "gs://${bucket%%/*}" --raw '--format=value(projectNumber)')
[[ $owner == "$(gcloud projects describe "$project" '--format=value(projectNumber)')" ]] ||
  die "The bucket of $uri does not belong to project $project."

gcloud storage "${list[@]}"
echo "Target: $target   Project: $project   Account: $(gcloud config get-value account)"
if [[ $# == 0 ]]; then
  echo "Dry run. Nothing deleted."
  exit
fi

echo "Deletion may be permanent and includes objects added after this listing. A failure stops the batch without rollback."
if ! IFS= read -rp "Delete $mode $uri? [y/N] " answer || [[ $answer != [yY] ]]; then
  die "Cancelled. Nothing deleted."
fi
gcloud storage "${remove[@]}"
