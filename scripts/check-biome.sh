#!/bin/bash

set -euo pipefail

exec biome check --error-on-warnings "$@" .
