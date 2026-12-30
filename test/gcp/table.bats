#!/usr/bin/env bats
# bats file_tags=host

bats_require_minimum_version 1.5.0

setup() {
  cd -- "$BATS_TEST_DIRNAME/../../gcp" || return
  export PYTHONPATH=src
}

@test "format_table aligns columns without padding the final cell" {
  .venv/bin/python - <<'PY'
from gcp_cli.table import format_table

rows = [("NAME", "ID", "STATUS"), ("api", "123", "OK")]
assert format_table(rows) == "NAME  ID   STATUS\napi   123  OK"
PY
}

@test "format_table returns an empty string for empty input" {
  .venv/bin/python - <<'PY'
from gcp_cli.table import format_table

assert format_table([]) == ""
PY
}

@test "format_table rejects rows with too few or too many columns" {
  .venv/bin/python - <<'PY'
from unittest import TestCase

from gcp_cli.table import format_table

for row in [("api",), ("api", "123", "OK")]:
    with TestCase().assertRaises(ValueError):
        format_table([("NAME", "ID"), row])
PY
}
