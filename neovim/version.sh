#!/usr/bin/env bash

set -euo pipefail
cd "$(dirname "$0")"

cat Dockerfile restore.lua nvim/lazy-lock.json | git hash-object --stdin
