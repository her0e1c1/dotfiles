#!/bin/bash

set -euo pipefail

exec biome check "$@" .
