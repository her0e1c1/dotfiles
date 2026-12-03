#!/bin/bash
# shellcheck source-path=SCRIPTDIR

# Add the missing packages of the target.

set -euo pipefail

# shellcheck source=lib/steps.sh
source "$(dirname -- "${BASH_SOURCE[0]}")/lib/steps.sh"

run_phase install "$@"
