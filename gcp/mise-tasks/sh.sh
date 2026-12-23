#!/usr/bin/env bash
#MISE description="Run a shell script in the Google Cloud CLI image"
#MISE raw=true
#MISE quiet=true
#USAGE arg "<script>" help="Script path, relative to the current directory"
#USAGE arg "[args]..." var=#true help="Arguments for the script"
set -euo pipefail

# Keep script arguments out of the task log and forward them unchanged.
exec ./compose.sh ops run --rm -q -w "/workspace${MISE_ORIGINAL_CWD#"$MISE_PROJECT_ROOT"}" gcloud bash -- "$@"
