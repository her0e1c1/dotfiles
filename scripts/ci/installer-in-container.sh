#!/usr/bin/env bash

# Runs inside the container that installer.sh starts.

set -euo pipefail
trap 'printf "Installer check failed (line %s): %s\n" "$LINENO" "$BASH_COMMAND" >&2' ERR

# The scripts call sudo, which the bare image lacks.
apt-get update
apt-get install -y sudo

cp -R /src ~/dotfiles
cd ~/dotfiles
./scripts/bootstrap.sh wsl
test -L ~/.tmux.conf

# Karabiner-Elements watches its directory, so the directory is the link.
test "$(readlink ~/.config/karabiner)" = ~/dotfiles/home/.config/karabiner

# Apps write their JSON settings, so the sync merges the repository's keys into a real file, and a
# second sync keeps the keys the app added.
test -f ~/.claude/settings.json && test ! -L ~/.claude/settings.json
jq '.permissions.allow = ["Bash(ls)"] | .permissions.defaultMode = "ask"' ~/.claude/settings.json >/tmp/settings.json
cp /tmp/settings.json ~/.claude/settings.json
./scripts/sync.sh wsl --step dotfiles
jq --exit-status '.permissions == {"allow": ["Bash(ls)"], "defaultMode": "auto"}' ~/.claude/settings.json

# WSL runs the Neovim that apt installs. The Docker launcher is linked only with NEOVIM_IMAGE=on.
test ! -e ~/.local/bin/nvim
# The inner shell expands the variables.
# shellcheck disable=SC2016
env -i HOME="$HOME" TERM=xterm bash -lc 'test "$(command -v nvim)" = /usr/bin/nvim && test "$EDITOR" = nvim'

# sh login shells read .profile too, and a nested shell must not add a directory to PATH twice.
# shellcheck disable=SC2016
env -i HOME="$HOME" sh -lc 'test "$LANG" = C.UTF-8'
# Interactive shells print warnings, so mark the line to read.
# shellcheck disable=SC2016
dups=$(env -i HOME="$HOME" TERM=xterm bash -lic 'bash -ic "echo \"PATH=\$PATH\""' 2>/dev/null |
  sed -n 's/^PATH=//p' | tr : '\n' | sort | uniq -d)
test -z "$dups" || {
  echo "Duplicated in PATH: $dups" >&2; exit 1
}

# The login shell must run the locked mise tools, both interactive and not.
for mode in -lc -lic; do
  # The inner shell expands the variables.
  # shellcheck disable=SC2016
  env -i HOME="$HOME" TERM=xterm bash "$mode" 'for tool in btop direnv fzf gh glow rg tmux; do
    path=$(command -v "$tool") && [[ $path == "$HOME"/.local/share/mise/* ]] || { echo "$tool: ${path:-missing}"; exit 1; }
  done'
done
env -i HOME="$HOME" TERM=xterm bash -lic 'declare -F _direnv_hook'

# Both the configured locale and its character encoding must work in a fresh login shell.
env -i HOME="$HOME" TERM=xterm bash -lc 'test "$LANG" = C.UTF-8 && test "$LC_ALL" = C.UTF-8 && test "$LANGUAGE" = C.UTF-8 && test "$(locale charmap 2>&1)" = UTF-8'

# doctor must fail on a missing link and a leftover one, and change neither.
rm ~/.tmux.conf
ln -s ~/dotfiles/gone ~/.leftover
if output=$(./scripts/doctor.sh wsl 2>&1); then
  echo "$output"
  echo "Expected failure: ./scripts/doctor.sh wsl" >&2
  exit 1
fi
echo "$output"
grep -q "Not linked: ~/.tmux.conf" <<<"$output"
grep -q "Broken link: ~/.leftover" <<<"$output"
test ! -e ~/.tmux.conf
test -L ~/.leftover

# --fix must repair both. A local run copies a checkout with edits, which it cannot fix, so ignore
# the exit status.
output=$(./scripts/doctor.sh wsl --fix 2>&1 || true)
echo "$output"
grep -q "Removed broken link: ~/.leftover" <<<"$output"
test -L ~/.tmux.conf
test ! -L ~/.leftover
output=$(./scripts/doctor.sh wsl 2>&1 || true)
echo "$output"
grep -q "Checking wsl" <<<"$output"
if grep -qE "Not linked|Broken link|Missing" <<<"$output"; then
  echo "Expected no missing packages or links after doctor --fix" >&2
  exit 1
fi

# --fix cannot replace a directory where a link belongs, so it must report it and fail.
rm ~/.tigrc
mkdir ~/.tigrc
if output=$(./scripts/doctor.sh wsl --fix 2>&1); then
  echo "$output"
  echo "Expected failure: ./scripts/doctor.sh wsl --fix" >&2
  exit 1
fi
echo "$output"
grep -q "is a directory" <<<"$output"
grep -q "Problems left" <<<"$output"
rmdir ~/.tigrc
./scripts/sync.sh wsl --step dotfiles

# Older installers linked the whole ~/.claude/skills into the checkout. The sync must stop there
# instead of writing through that link into the repository.
repo_link=$(readlink .claude/skills/confirm-typo)
rm -rf ~/.claude/skills
ln -s ~/dotfiles/.claude/skills ~/.claude/skills
if output=$(./scripts/sync.sh wsl --step dotfiles 2>&1); then
  echo "$output"
  echo "Expected failure: ./scripts/sync.sh wsl --step dotfiles" >&2
  exit 1
fi
echo "$output"
grep -q "is a link into" <<<"$output"
test "$(readlink .claude/skills/confirm-typo)" = "$repo_link"
rm ~/.claude/skills
./scripts/sync.sh wsl --step dotfiles
test -L ~/.claude/skills/confirm-typo

# Read every item on a line, without interpreting quoted strings or brackets in comments.
config_dir=$(mktemp -d)
cat >"$config_dir/targets.toml" <<'EOF'
[test]
sync = ["dotfiles", "vscode"]
packages = [
  "git", "tmux", # "not a package" ]
  "fzf",
]
EOF
output=$(SCRIPTS_DIR="$config_dir" bash -c 'source scripts/lib/common.sh; config_array test sync; config_packages test')
test "$output" = $'dotfiles\nvscode\ngit\ntmux\nfzf'
rm -r "$config_dir"

# A syntax slip in targets.toml makes the parser print nothing, so the installer must fail on it.
sed -i 's/^packages = \[/packages=[/' scripts/targets.toml
output=$(./scripts/install.sh wsl --step apt 2>&1 || true)
echo "$output"
grep -q "No packages for apt" <<<"$output"
