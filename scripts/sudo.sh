#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# Apply the system settings that need administrator rights.

set -euo pipefail

# shellcheck source=lib/steps.sh
source "$(dirname -- "${BASH_SOURCE[0]}")/lib/steps.sh"

run_phase sudo "$@"
