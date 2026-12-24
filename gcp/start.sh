#!/usr/bin/env bash
# Open Bash in the caller's directory with the commands of bin/ first on PATH, until exit.
# They are on PATH only here, because another cloud brings its own kubectl.
set -euo pipefail
cd "$(dirname "$0")"

GCP_TARGET=${1:-${GCP_TARGET:-}}
if [[ -n $GCP_TARGET ]]; then
  file=$(./target.sh "$GCP_TARGET")
  if [[ ! -f $file ]]; then
    echo "Missing $file. Create it with: gcp add-target $GCP_TARGET --project PROJECT_ID" >&2
    exit 2
  fi
  export GCP_TARGET
  hint=
else
  # gcloud projects list finds the project ID for the first target.
  hint=" No target is selected. Choose one with gcp_use."
fi
echo "gcloud, bq, kubectl and k9s work until you type exit.$hint"

# The profile puts it first on PATH, because the profile itself changes PATH.
export SESSION_BIN=$PWD/bin
# The gcp command sets it for its own mise. In the session it would hide the tasks of ~/dotfiles.
unset MISE_CEILING_PATHS
# mise runs the task in gcp/.
cd "$MISE_ORIGINAL_CWD"
# Bash exits with the status of the last command, which mise would report as a failed task.
bash || true
