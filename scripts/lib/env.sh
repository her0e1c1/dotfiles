# shellcheck shell=bash

# The settings in $ENV_FILE. Every script reads them through env_value, so a value is the same
# whether a Windows editor saved the file with CRLF line endings or not. Runs under macOS
# /bin/bash 3.2.

# Print the value of KEY from its last line in $ENV_FILE, without the line's CR. The value is empty
# when the file or the key is missing.
# Usage: env_value KEY
env_value() {
  [[ -f "$ENV_FILE" ]] || return 0
  awk -v key="$1=" '
    { sub(/\r$/, "") }
    index($0, key) == 1 { value = substr($0, length(key) + 1) }
    END { print value }
  ' "$ENV_FILE"
}
