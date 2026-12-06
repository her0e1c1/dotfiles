#!/usr/bin/env bash
set -euo pipefail

: "${CLOUDSDK_CORE_PROJECT:?CLOUDSDK_CORE_PROJECT is required}"

# gcloud's own prompt defaults to yes, so make the caller type the project ID instead.
read -r -p "Type the project ID to delete it (${CLOUDSDK_CORE_PROJECT}): " answer
if [[ "${answer}" != "${CLOUDSDK_CORE_PROJECT}" ]]; then
  echo "Aborted: the input does not match ${CLOUDSDK_CORE_PROJECT}" >&2
  exit 1
fi

gcloud projects delete "${CLOUDSDK_CORE_PROJECT}" --quiet

echo "Deleted ${CLOUDSDK_CORE_PROJECT}. Restore it within 30 days: gcloud projects undelete ${CLOUDSDK_CORE_PROJECT}"
