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

# Commit as a user would. The test sets no Git identity in .env.
commit() {
  git -c user.name=ci -c user.email=ci@localhost commit -qm "$1"
}

# doctor must fail on a missing link and on a link to a file that a commit deleted from home/, and
# change neither.
echo leftover >home/.leftover
git add home/.leftover
commit "Add .leftover"
./scripts/sync.sh wsl --step dotfiles
git rm -q home/.leftover
commit "Remove .leftover"
rm ~/.tmux.conf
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
grep -qx "  removed: .leftover" <<<"$output"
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
repo_link=$(readlink .claude/skills/dotfiles-confirm-typo)
rm -rf ~/.claude/skills
ln -s ~/dotfiles/.claude/skills ~/.claude/skills
if output=$(./scripts/sync.sh wsl --step dotfiles 2>&1); then
  echo "$output"
  echo "Expected failure: ./scripts/sync.sh wsl --step dotfiles" >&2
  exit 1
fi
echo "$output"
grep -q "is a link into" <<<"$output"
test "$(readlink .claude/skills/dotfiles-confirm-typo)" = "$repo_link"
rm ~/.claude/skills
./scripts/sync.sh wsl --step dotfiles
test -L ~/.claude/skills/dotfiles-confirm-typo

# Sync must remove the link to a file that a commit deleted from home/, at any depth, with the
# folders that only held it. It must keep a link that points outside ~/dotfiles or to a file that
# exists (#291).
mkdir -p home/.agents/gone/a/b
echo gone >home/.agents/gone/a/b/gone.txt
git add home/.agents/gone
commit "Add gone.txt"
./scripts/sync.sh wsl --step dotfiles
git rm -rq home/.agents/gone
commit "Remove gone.txt"
ln -s /gone ~/.outside
output=$(./scripts/sync.sh wsl --step dotfiles 2>&1)
echo "$output"
grep -qx "  removed: .agents/gone/a/b/gone.txt" <<<"$output"
grep -qx "  removed: .agents/gone/" <<<"$output"
test ! -e ~/.agents/gone
test -L ~/.outside
test -L ~/.tmux.conf
output=$(./scripts/doctor.sh wsl 2>&1 || true)
if grep -q "Broken link" <<<"$output"; then
  echo "$output"
  echo "Expected no broken links after sync" >&2
  exit 1
fi
rm ~/.outside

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

# A .env made from .env.example has only a commented TARGET, so sync must save the target it ran
# with (#430).
cp .env.example .env
./scripts/sync.sh wsl --step dotfiles
grep -qx TARGET=wsl .env

# Windows editors save .env with CRLF line endings. Sync must fill an empty TARGET=, resolve it on
# the next run (#461), and read every value without the CR (#485).
printf '%s\r\n' TARGET= GIT_USER_NAME=ci >.env
./scripts/sync.sh wsl --step dotfiles
./scripts/sync.sh --step dotfiles
test "$(git config --global --includes user.name)" = ci

# An interactive login shell prints nothing once sync wrote the Git identity (#349). Without a
# terminal, bash -i reports that it has no job control, so drop those two lines.
printf 'TARGET=wsl\nGIT_USER_NAME=ci\n' >.env
./scripts/sync.sh --step dotfiles
test "$(git config --global --includes user.name)" = ci
output=$(env -i HOME="$HOME" TERM=xterm bash -lic true 2>&1 </dev/null)
output=$(grep -vE 'cannot set terminal process group|no job control in this shell' <<<"$output" || true)
if [[ -n $output ]]; then
  echo "$output"
  echo "Expected no output from an interactive login shell" >&2
  exit 1
fi

# A prompt hook set before .profile runs, as Terminal.app sets one, must survive (#470).
# PROMPT_COMMAND runs at each prompt, so an interactive shell reads the check from stdin.
# The inner shell expands the variable.
# shellcheck disable=SC2016
output=$(env -i HOME="$HOME" TERM=xterm PROMPT_COMMAND=outer_hook bash -li 2>&1 <<<'echo "hooks: $PROMPT_COMMAND"')
grep -q 'hooks: .*outer_hook' <<<"$output"

# An interactive shell runs mise activate, which takes the mise shims out of PATH, so check a
# non-interactive shell too.
for inner in 'bash -lic' 'bash -lc'; do
  path=$(env -i HOME="$HOME" TERM=xterm bash -lic "$inner 'printenv PATH'" 2>/dev/null </dev/null)
  duplicates=$(tr : '\n' <<<"$path" | sort | uniq -d)
  if [[ -n $duplicates ]]; then
    echo "$path"
    echo "Expected no duplicate PATH entries in $inner: $duplicates" >&2
    exit 1
  fi
done

# The vscode step must keep a real settings file, which holds settings changed in VS Code itself,
# and link the file once it is gone (#313).
vscode_settings=~/.config/Code/User/settings.json
mkdir -p "$(dirname "$vscode_settings")"
echo '{"editor.fontSize": 20}' >"$vscode_settings"
./scripts/sync.sh wsl --step vscode
test ! -L "$vscode_settings"
test "$(cat "$vscode_settings")" = '{"editor.fontSize": 20}'
rm "$vscode_settings"
./scripts/sync.sh wsl --step vscode
test "$(readlink "$vscode_settings")" = "$PWD/config/vscode/settings.json"

remotes=$(mktemp -d)
git config --system url."$remotes/".insteadOf https://github.com/
git init -q --bare -b master "$remotes/test/app.git"
seed=$(mktemp -d)
git clone -q "$remotes/test/app.git" "$seed"
stale_date=2020-01-01T00:00:00Z
printf '1\n2\n3\n4\n5\n' >"$seed/a"
git -C "$seed" add a
GIT_AUTHOR_DATE=$stale_date GIT_COMMITTER_DATE=$stale_date git -C "$seed" commit -qm first
git -C "$seed" push -q origin master

echo REPOSITORIES=test/app >>.env
output=$(./scripts/doctor.sh wsl 2>&1 || true)
grep -q "Not cloned: test/app" <<<"$output"
./scripts/sync.sh wsl --step repositories
test "$(git -C ~/repo/app config --get remote.origin.url)" = https://github.com/test/app.git
output=$(./scripts/doctor.sh wsl 2>&1 || true)
if grep -q "Not cloned" <<<"$output"; then
  echo "$output"
  echo "Expected doctor to find the clone" >&2
  exit 1
fi

# The sync must fast-forward the clone and keep an uncommitted edit in a file that the incoming
# commit also changes (#495).
sed -i 1s/1/one/ "$seed/a"
GIT_AUTHOR_DATE=$stale_date GIT_COMMITTER_DATE=$stale_date git -C "$seed" commit -qam second
git -C "$seed" push -q origin master
sed -i 5s/5/five/ ~/repo/app/a
./scripts/sync.sh wsl --step repositories
test "$(git -C ~/repo/app log -1 --format=%s)" = second
test "$(sed -n 5p ~/repo/app/a)" = five

# clean must discard the edit and delete a stale branch, but keep the default branch while another
# branch is checked out, even though it is stale too (#340).
git -C ~/repo/app branch stale HEAD~1
git -C ~/repo/app switch -qc work
# The branch cleaner asks gh for open pull requests, which needs a GitHub login and would query the
# real test/app. An exported function reports none to clean-repositories.sh, and wins over the gh
# that .profile puts first on PATH.
# shellcheck disable=SC2329
gh() { :; }
export -f gh
./scripts/clean-repositories.sh || true
unset -f gh
test "$(sed -n 5p ~/repo/app/a)" = 5
git -C ~/repo/app show-ref -q --verify refs/heads/master
if git -C ~/repo/app show-ref -q --verify refs/heads/stale; then
  echo "Expected clean to delete the stale branch" >&2
  exit 1
fi

# A syntax slip in targets.toml makes the parser print nothing, so the installer must fail on it.
sed -i 's/^packages = \[/packages=[/' scripts/targets.toml
output=$(./scripts/install.sh wsl --step apt 2>&1 || true)
echo "$output"
grep -q "No packages for apt" <<<"$output"
