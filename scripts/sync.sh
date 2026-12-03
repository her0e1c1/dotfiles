#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# Apply this repository to the home directory and user settings, without sudo.

set -euo pipefail

# shellcheck source=lib/steps.sh
source "$(dirname -- "${BASH_SOURCE[0]}")/lib/steps.sh"

run_phase sync "$@"
