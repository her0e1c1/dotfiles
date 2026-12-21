#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# Update what the target has installed, without adding anything.

set -euo pipefail

# shellcheck source=lib/steps.sh
source "$(dirname -- "${BASH_SOURCE[0]}")/lib/steps.sh"

run_phase upgrade "$@"
