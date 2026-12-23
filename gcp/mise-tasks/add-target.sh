#!/usr/bin/env bash
#MISE description="Create ~/.config/gcp/<name>.env or add missing keys as comments"
#MISE raw=true
#USAGE arg "[name]" help="Target name, such as foo-dev. Without it, the task asks on a terminal"
set -euo pipefail

# Prompt only here. Adding a target never selects it for a cloud operation.
name=${1:-}
if [[ -z $name && -t 0 ]]; then
  for env in "$HOME"/.config/gcp/*.env; do
    [[ ! -e $env ]] || echo "Existing target: $(basename "$env" .env)" >&2
  done
  printf 'Target name (for example foo-dev): ' >&2
  # Ctrl-D counts as an empty answer, which target.sh rejects.
  read -r name || true
fi
file=$(./target.sh "$name")
umask 077
mkdir -p "${file%/*}"
touch "$file"
echo "$file"
# Start on a new line, so the first appended key does not join the last line.
[[ -z $(tail -c1 "$file") ]] || echo >>"$file"

# Append only commented examples. Count both live and commented Compose assignments,
# including `export KEY=value`, `KEY = value` and `KEY: value`.
while IFS= read -r line; do
  [[ $line =~ ^"# "([A-Za-z_][A-Za-z0-9_]*)= ]] || continue
  key=${BASH_REMATCH[1]}
  grep -Eq "^[[:space:]]*(#[[:space:]]*)?(export[[:space:]]+)?${key}[[:space:]]*[=:]" "$file" || {
    echo "$line" >>"$file"
    echo "added $key"
  }
done <.env.example

# An empty value, quoted or not, does not count.
if ! grep -Eq "^[[:space:]]*(export[[:space:]]+)?GOOGLE_CLOUD_PROJECT[[:space:]]*[=:][[:space:]]*[\"']?[^[:space:]\"'#]" "$file"; then
  echo "Uncomment GOOGLE_CLOUD_PROJECT and set it in $file"
  echo "Only the commands that use the other keys need them."
fi
echo "To use this target in this shell, run gcloud_projects or: export GCP_TARGET=$name"
