#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# Apply the system settings, which need administrator rights. Run as your usual user.

set -euo pipefail

# shellcheck source=lib/steps.sh
source "$(dirname -- "${BASH_SOURCE[0]}")/lib/steps.sh"

run_phase system "$@"
