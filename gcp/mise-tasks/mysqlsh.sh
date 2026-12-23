#!/usr/bin/env bash
#MISE description="Check the server for a MySQL upgrade and save upgrade-check.$GCP_TARGET.txt"
#MISE quiet=true
#USAGE arg "[args]..." var=#true help="Options for the check, such as --target-version=8.4.0"
set -euo pipefail

exec ./compose.sh sql run --rm -q mysql bash scripts/mysql/check-for-server-upgrade.sh "$@"
