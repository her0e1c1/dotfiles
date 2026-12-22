#!/usr/bin/env bash

# Runs inside the container that installer.sh starts.

set -Eeuo pipefail
trap 'printf "Installer check failed (line %s): %s\n" "$LINENO" "$BASH_COMMAND" >&2' ERR

if ((EUID == 0)); then
  # Root would set up its own account, so every entry point must stop before it writes a file (#26).
  home=$(mktemp -d)
  for script in bootstrap install sync system upgrade doctor; do
    if output=$(HOME=$home bash "/src/scripts/$script.sh" wsl 2>&1); then
      echo "$output"
      echo "Expected failure as root: $script.sh" >&2
      exit 1
    fi
    echo "$output"
    grep -q "not as root" <<<"$output"
  done
  test -z "$(ls -A "$home")"

  # The scripts call sudo, which the bare image lacks.
  apt-get update
  apt-get install -y sudo
  # Run the rest as a usual user whose home starts from the /etc/skel startup files, as on WSL. CI
  # has no one to type a sudo password. useradd leaves the login shell at /bin/sh, so the shell
  # step must change it for this user.
  useradd -m ci
  echo 'ci ALL=(ALL) NOPASSWD:ALL' >/etc/sudoers.d/ci
  exec sudo -u ci -H bash "${BASH_SOURCE[0]}"
fi

# Usage: fresh_bash [NAME=VALUE...] bash ARGS...
# Starts Bash with a clean environment, as a new terminal does. A startup loop (#71) must fail
# the check, not hang until the job times out. An interactive Bash ignores SIGTERM, so send KILL.
fresh_bash() {
  timeout -s KILL 30 env -i HOME="$HOME" TERM=xterm "$@"
}

cp -R /src ~/dotfiles
cd ~/dotfiles
./scripts/bootstrap.sh wsl
test -L ~/.tmux.conf
# The shell step must change the login shell of the user that ran bootstrap, through sudo.
test "$(getent passwd "$(id -un)" | cut -d: -f7)" = /bin/bash
# No wsl step installs Claude Code, and the claude-plugins step skips a machine without it.
fresh_bash bash -lc '! command -v claude'
./scripts/claude-plugins.sh check

# install only adds what is missing, and upgrade only updates what is installed. The image is older
# than the archive, so packages wait to be upgraded. install must leave each at its version, and
# upgrade must leave none. upgrade is how WSL leaves the mise it was first given: a mise from June
# 2026 made Tab after mise fail with "usage CLI not found".
upgradable=$(apt list --upgradable 2>/dev/null | tail -n +2)
test -n "$upgradable"
./scripts/install.sh wsl
test "$(apt list --upgradable 2>/dev/null | tail -n +2)" = "$upgradable"
mise run upgrade
test -z "$(apt list --upgradable 2>/dev/null | tail -n +2)"

# Docker Desktop appends PATH lines to ~/.profile, so sync must remove an older ~/.profile link into the checkout (#289).
rm -f ~/.profile
ln -s ~/dotfiles/home/.profile ~/.profile
echo .profile >>~/.local/state/dotfiles/links
./scripts/sync.sh --step dotfiles
test ! -L ~/.profile
checkout_status=$(git status --porcelain)
# shellcheck disable=SC2016
echo 'export PATH="$PATH:/opt/docker-desktop/bin"' >>~/.profile
test "$(git status --porcelain)" = "$checkout_status"
rm ~/.profile

# The login shell must run the locked mise tools, both interactive and not.
for mode in -lc -lic; do
  # The inner shell expands the variables.
  # shellcheck disable=SC2016
  fresh_bash bash "$mode" 'for tool in btop chrome-devtools direnv fzf gh glow node rg tmux; do
    path=$(command -v "$tool") && [[ $path == "$HOME"/.local/share/mise/* ]] || { echo "$tool: ${path:-missing}"; exit 1; }
  done'
done
fresh_bash bash -lic 'declare -F _direnv_hook'
test -f ~/.claude/skills/chrome-devtools-cli/SKILL.md

# Feed Readline real Tab and Shift-Tab sequences. fzf's filter selects a match
# without a terminal. Ctrl-a then prepends echo so the completed line is printed.
output=$(
  {
    printf 'g chec\t\001echo \n'
    echo 'export FZF_DEFAULT_OPTS=--filter=crte'
    printf 'gh pr \e[Z\001echo \n'
    echo 'export FZF_DEFAULT_OPTS=--filter=doctor-fix'
    printf 'm \e[Z\001echo \n'
  } | fresh_bash bash -li 2>/dev/null
)
echo "$output"
grep -qx 'g checkout' <<<"$output"
grep -qx 'gh pr create' <<<"$output"
grep -qx 'm doctor-fix' <<<"$output"

# Commands without a completion file complete from --help: npm subcommand options, yargs-style
# subcommands, and options after "-". spy logs each run, so plain Tab, which completes a file
# name, must leave its log empty.
spy_log=$(mktemp -u)
printf '#!/bin/sh\necho "$*" >>%s\necho "  --loud  be loud"\n' "$spy_log" >~/.local/bin/spy
chmod +x ~/.local/bin/spy
output=$(printf 'spy AGENTS.m\t\001echo \n' | fresh_bash bash -li 2>/dev/null)
echo "$output"
grep -qx 'spy AGENTS.md' <<<"$output"
test ! -e "$spy_log"
output=$(
  {
    printf 'npm install --save-d\t\001echo \n'
    printf 'chrome-devtools sto\t\001echo \n'
    printf 'fzf --hei\t\001echo \n'
    printf 'spy --lo\t\001echo \n'
  } | fresh_bash bash -li 2>/dev/null
)
echo "$output"
grep -qx 'npm install --save-dev' <<<"$output"
grep -qx 'chrome-devtools stop' <<<"$output"
grep -qx 'fzf --height=' <<<"$output"
grep -qx 'spy --loud' <<<"$output"
rm ~/.local/bin/spy "$spy_log"

# With no terminal, fzf filters the supplied paths in place of walking the tree.
# shellcheck disable=SC2016 # The inner Bash expands these lines.
output=$(printf '%s\n' \
  'export FZF_DEFAULT_OPTS="--filter=picker --no-sort"' \
  'READLINE_LINE="cp dest" READLINE_POINT=3' \
  'fzf_insert_paths < <(printf "%s\n" "picker file" "picker two")' \
  'echo "$READLINE_LINE"' | fresh_bash bash -li 2>/dev/null)
echo "$output"
grep -Fxq 'cp picker\ file picker\ two dest' <<<"$output"

# --filter hides the query, so --select-1 checks it: fzf picks without a terminal only when the
# query matches one path.
# shellcheck disable=SC2016 # The inner Bash expands these lines.
output=$(printf '%s\n' \
  'export FZF_DEFAULT_OPTS=--select-1' \
  'READLINE_LINE="cp --from=./my\ fi dest" READLINE_POINT=18' \
  'fzf_insert_paths < <(printf "%s\n" "my file" "my notes" "a file")' \
  'echo "${READLINE_LINE:0:READLINE_POINT}|${READLINE_LINE:READLINE_POINT}"' |
  fresh_bash bash -li 2>/dev/null)
echo "$output"
grep -Fxq 'cp --from=./my\ file | dest' <<<"$output"

# Both the configured locale and its character encoding must work in a fresh login shell.
fresh_bash bash -lc 'test "$LANG" = C.UTF-8 && test "$LC_ALL" = C.UTF-8 && test "$LANGUAGE" = C.UTF-8 && test "$(locale charmap 2>&1)" = UTF-8'

# doctor must fail on a missing link and on a link to a file that home/ no longer has, at any depth,
# and change neither.
mkdir -p home/.agents/gone/a/b
echo gone >home/.agents/gone/a/b/gone.txt
./scripts/sync.sh wsl --step dotfiles
rm -r home/.agents/gone
rm ~/.tmux.conf
ln -s /gone ~/.outside
if output=$(./scripts/doctor.sh wsl 2>&1); then
  echo "$output"
  echo "Expected failure: ./scripts/doctor.sh wsl" >&2
  exit 1
fi
echo "$output"
grep -q "Not linked: ~/.tmux.conf" <<<"$output"
grep -q "Broken link: ~/.agents/gone/a/b/gone.txt" <<<"$output"
test ! -e ~/.tmux.conf
test -L ~/.agents/gone/a/b/gone.txt

# --fix must repair both, remove the folders that only held the link, and keep a link that points
# outside ~/dotfiles (#291). A local run copies a checkout with edits, which it cannot fix, so
# ignore the exit status.
output=$(./scripts/doctor.sh wsl --fix 2>&1 || true)
echo "$output"
grep -qx "  removed: .agents/gone/a/b/gone.txt" <<<"$output"
grep -qx "  removed: .agents/gone/" <<<"$output"
test -L ~/.tmux.conf
test ! -e ~/.agents/gone
test -L ~/.outside
rm ~/.outside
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
output=$(fresh_bash bash -lic true 2>&1 </dev/null)
output=$(grep -vE 'cannot set terminal process group|no job control in this shell' <<<"$output" || true)
if [[ -n $output ]]; then
  echo "$output"
  echo "Expected no output from an interactive login shell" >&2
  exit 1
fi

# A prompt hook set before the shell profile runs, as Terminal.app sets one, must survive (#470).
# PROMPT_COMMAND runs at each prompt, so an interactive shell reads the check from stdin.
# The inner shell expands the variable.
# shellcheck disable=SC2016
output=$(fresh_bash PROMPT_COMMAND=outer_hook bash -li 2>&1 <<<'echo "hooks: $PROMPT_COMMAND"')
grep -q 'hooks: .*outer_hook' <<<"$output"

# Bash expands PS1 again at each prompt, so a branch name that holds a command substitution must
# show as text and not run (#730). Git forbids spaces in branch names, so the name uses ${IFS}.
prompt_repo=$(mktemp -d)
# shellcheck disable=SC2016
git -C "$prompt_repo" init -q -b 'p$(touch${IFS}ran)'
output=$(fresh_bash bash -li 2>&1 <<<"cd '$prompt_repo'")
if [[ -e $prompt_repo/ran ]]; then
  echo "Expected the prompt not to run the branch name as a command" >&2
  exit 1
fi
# shellcheck disable=SC2016
grep -qF 'p$(touch${IFS}ran)' <<<"$output"

# An interactive shell runs mise activate, which takes the mise shims out of PATH, so check a
# non-interactive shell too.
for inner in 'bash -lic' 'bash -lc'; do
  path=$(fresh_bash bash -lic "$inner 'printenv PATH'" 2>/dev/null </dev/null)
  duplicates=$(tr : '\n' <<<"$path" | sort | uniq -d)
  if [[ -n $duplicates ]]; then
    echo "$path"
    echo "Expected no duplicate PATH entries in $inner: $duplicates" >&2
    exit 1
  fi
done

# The vscode step copies settings to VS Code for Windows, found through WSL interop, which these
# stubs stand in for. It must keep a settings file that differs, which holds settings changed in
# VS Code itself, and copy the file once it is gone (#313, #130).
interop=$(mktemp -d)
appdata=$(mktemp -d)
cat >"$interop/cmd.exe" <<STUB
#!/bin/sh
printf '%s\r\n' '$appdata'
STUB
cat >"$interop/wslpath" <<'STUB'
#!/bin/sh
echo "$2"
STUB
chmod +x "$interop/cmd.exe" "$interop/wslpath"
vscode_settings=$appdata/Code/User/settings.json
mkdir -p "$(dirname "$vscode_settings")"
echo '{"editor.fontSize": 20}' >"$vscode_settings"
PATH="$interop:$PATH" ./scripts/sync.sh wsl --step vscode
test "$(cat "$vscode_settings")" = '{"editor.fontSize": 20}'
rm "$vscode_settings"
PATH="$interop:$PATH" ./scripts/sync.sh wsl --step vscode
test ! -L "$vscode_settings"
cmp config/vscode/settings.json "$vscode_settings"
output=$(PATH="$interop:$PATH" ./scripts/doctor.sh wsl 2>&1 || true)
if grep -F 'Not copied' <<<"$output"; then
  echo "Expected doctor to accept the copied VS Code settings" >&2
  exit 1
fi

remotes=$(mktemp -d)
sudo git config --system url."$remotes/".insteadOf https://github.com/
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

# clean must save tracked and untracked changes in the stash, leave ignored files, and delete a stale
# branch, but keep the default branch while another branch is checked out, even though it is stale
# too (#340, #719). ~/dotfiles gets a remote as well, so that every checkout can fetch and clean
# must succeed. A pull request build has a detached HEAD, and master must point at it.
app=~/repo/app
dotfiles_remote=$remotes/her0e1c1/dotfiles.git
git clone -q --bare . "$dotfiles_remote"
git -C "$dotfiles_remote" update-ref refs/heads/master HEAD
git -C "$dotfiles_remote" symbolic-ref HEAD refs/heads/master
git remote set-url origin https://github.com/her0e1c1/dotfiles.git
git fetch -q origin
git remote set-head origin master
GIT_COMMITTER_DATE=$stale_date git -C "$app" branch stale HEAD~1
git -C "$app" switch -qc work
echo .env >>"$app/.git/info/exclude"
echo draft >"$app/draft"
echo secret >"$app/.env"
# The branch cleaner asks gh for open pull requests, which needs a GitHub login and would query the
# real test/app. An exported function reports none to clean-repositories.sh, and wins over the gh
# that the shell profile puts first on PATH.
# shellcheck disable=SC2329
gh() { :; }
export -f gh
./scripts/clean-repositories.sh
test -z "$(git -C "$app" status --porcelain)"
test "$(git -C "$app" show 'stash@{0}:a' | sed -n 5p)" = five
test "$(git -C "$app" show 'stash@{0}^3:draft')" = draft
test "$(cat "$app/.env")" = secret
git -C "$app" show-ref -q --verify refs/heads/master
if git -C "$app" show-ref -q --verify refs/heads/stale; then
  echo "Expected clean to delete the stale branch" >&2
  exit 1
fi

# In the middle of a rebase or merge with resolved conflicts, clean must leave the clone and its
# stale branches alone, so that the operation can still be finished, and clean the next clone (#727).
git clone -q --bare "$remotes/test/app.git" "$remotes/test/other.git"
git clone -q https://github.com/test/other.git ~/repo/other
echo REPOSITORIES=test/app,test/other >>.env
for operation in rebase merge; do
  GIT_COMMITTER_DATE=$stale_date git -C "$app" branch -f stale master~1
  git -C "$app" switch -qc "$operation" master~1
  sed -i 1s/1/mine/ "$app/a"
  git -C "$app" commit -qam "$operation"
  git -C "$app" "$operation" master || true
  printf 'both\n2\n3\n4\n5\n' >"$app/a"
  git -C "$app" add a
  echo "$operation" >>~/repo/other/a
  output=$(./scripts/clean-repositories.sh)
  echo "$output"
  grep -qF "Left $app alone, because a $operation is in progress." <<<"$output"
  test "$(git -C ~/repo/other show 'stash@{0}:a' | tail -n 1)" = "$operation"
  git -C "$app" show-ref -q --verify refs/heads/stale
  GIT_EDITOR=true git -C "$app" "$operation" --continue
  test "$(git -C "$app" show "$operation:a" | head -n 1)" = both
done
test "$(git -C "$app" log --format=%s master..rebase)" = rebase
test "$(git -C "$app" rev-parse merge^2)" = "$(git -C "$app" rev-parse master)"

# The same goes for the stale branches of ~/dotfiles.
GIT_COMMITTER_DATE=$stale_date git branch stale "$(GIT_AUTHOR_DATE=$stale_date GIT_COMMITTER_DATE=$stale_date git commit-tree -m stale 'HEAD^{tree}')"
git rev-parse HEAD >.git/MERGE_HEAD
./scripts/clean-repositories.sh
git show-ref -q --verify refs/heads/stale
rm .git/MERGE_HEAD
./scripts/clean-repositories.sh
if git show-ref -q --verify refs/heads/stale; then
  echo "Expected clean to delete the stale branch in ~/dotfiles" >&2
  exit 1
fi
unset -f gh

# mise run clean must stash ~/dotfiles, then run every step even when one fails, and fail at the end
# (#737). It runs in a home whose steps are stubs that log their arguments and fail when $FAIL names
# them.
clean_home=$(mktemp -d)
mkdir -p "$clean_home/dotfiles/scripts/lib"
cp scripts/clean.sh "$clean_home/dotfiles/scripts/"
cp scripts/lib/repositories.sh "$clean_home/dotfiles/scripts/lib/"
cat >"$clean_home/dotfiles/scripts/doctor.sh" <<'STUB'
#!/bin/bash
echo "${0##*/}${*:+ $*}" >>"$HOME/steps"
[[ ${FAIL-} != "${0##*/}" ]]
STUB
chmod +x "$clean_home/dotfiles/scripts/doctor.sh"
cp "$clean_home"/dotfiles/scripts/{doctor,clean-repositories}.sh
cp "$clean_home"/dotfiles/scripts/{doctor,disk-clean}.sh
git init -q "$clean_home/dotfiles"
git -C "$clean_home/dotfiles" add .
git -C "$clean_home/dotfiles" commit -qm first

# Usage: [FAIL=SCRIPT] run_clean [--force]
run_clean() {
  rm -f "$clean_home/steps"
  HOME=$clean_home MISE_TRUSTED_CONFIG_PATHS=~/dotfiles mise -C ~/dotfiles run clean "$@"
}

# Usage: expect_steps DISK_CLEAN_COMMAND
expect_steps() {
  diff - "$clean_home/steps" <<<$'doctor.sh --fix\nclean-repositories.sh\n'"$1"
}

echo draft >"$clean_home/dotfiles/draft"
if run_clean --bogus; then
  echo "Expected failure: mise run clean --bogus" >&2
  exit 1
fi
test -e "$clean_home/dotfiles/draft"
test ! -e "$clean_home/steps"
run_clean
expect_steps 'disk-clean.sh --if-low'
test ! -e "$clean_home/dotfiles/draft"
test "$(git -C "$clean_home/dotfiles" show 'stash@{0}^3:draft')" = draft
run_clean --force
expect_steps disk-clean.sh
for script in doctor clean-repositories disk-clean; do
  if FAIL=$script.sh run_clean; then
    echo "Expected mise run clean to fail with $script.sh" >&2
    exit 1
  fi
  expect_steps 'disk-clean.sh --if-low'
done
# A merge in progress keeps its changes, and the other steps still run (#727).
git -C "$clean_home/dotfiles" rev-parse HEAD >"$clean_home/dotfiles/.git/MERGE_HEAD"
echo draft >"$clean_home/dotfiles/draft"
run_clean
expect_steps 'disk-clean.sh --if-low'
test -e "$clean_home/dotfiles/draft"
rm "$clean_home/dotfiles/.git/MERGE_HEAD"
# Nothing may run on changes that the stash could not save.
touch "$clean_home/dotfiles/.git/index.lock"
if run_clean; then
  echo "Expected mise run clean to fail when the stash fails" >&2
  exit 1
fi
test ! -e "$clean_home/steps"
rm -rf "$clean_home"

# disk-clean must spare the caches and images while enough space is free with --if-low, and always
# clean without it (#747). uname, df, lsof and docker are stubs, so the macOS cleanup runs here.
disk_stubs=$(mktemp -d)
cat >"$disk_stubs/uname" <<'STUB'
#!/bin/bash
echo Darwin
STUB
cat >"$disk_stubs/df" <<'STUB'
#!/bin/bash
echo 'Filesystem 1G-blocks Used Available Capacity iused ifree %iused Mounted on'
echo "/dev/disk3s5 460 199 $FREE 47% 1 1 0% /System/Volumes/Data"
STUB
cat >"$disk_stubs/lsof" <<'STUB'
#!/bin/bash
[[ ${UV_RUNNING-} && $* == "-t $HOME/.cache/uv/.lock" ]] && echo 123
STUB
cat >"$disk_stubs/docker" <<'STUB'
#!/bin/bash
[[ $1 == info ]] || echo "$*" >>"$HOME/prunes"
STUB
chmod +x "$disk_stubs"/*
# The label in neovim/Dockerfile must be the one that the image prune keeps (#658), and the volume
# prune must not name --all, which would delete the volumes of stopped projects (#728).
label=$(sed -n 's/^LABEL \(.*\)=true$/\1/p' neovim/Dockerfile)
test -n "$label"
prunes="system prune --all --force --filter label!=$label
volume prune --force"

# Usage: FREE=GIB [UV_RUNNING=1] [GO_RUNNING=1] disk_clean [--if-low]
# Runs in a new home, disk_home, with a filled Go and uv cache.
disk_clean() {
  disk_home=$(mktemp -d)
  mkdir -p "$disk_home/Library/Caches/go-build/00" "$disk_home/.cache/uv"
  touch "$disk_home/Library/Caches/go-build/00/a" "$disk_home/.cache/uv/.lock"
  # rm cannot delete a file from a read-only directory, as when go build adds files while it runs.
  [[ -z ${GO_RUNNING-} ]] || chmod a-w "$disk_home/Library/Caches/go-build/00"
  HOME=$disk_home PATH="$disk_stubs:$PATH" ./scripts/disk-clean.sh "$@"
}

expect_cleaned() {
  test ! -e "$disk_home/Library/Caches/go-build"
  test ! -e "$disk_home/.cache/uv"
  test "$(cat "$disk_home/prunes")" = "$prunes"
}

if FREE=10 disk_clean --bogus; then
  echo "Expected failure: disk-clean.sh --bogus" >&2
  exit 1
fi
test -e "$disk_home/.cache/uv/.lock"
FREE=200 disk_clean --if-low >"$disk_stubs/output"
grep -F '200 GiB is free' "$disk_stubs/output"
test -e "$disk_home/Library/Caches/go-build/00/a"
test -e "$disk_home/.cache/uv/.lock"
test ! -e "$disk_home/prunes"
FREE=10 disk_clean --if-low
expect_cleaned
FREE=200 disk_clean
expect_cleaned
# A cache that a program is using must not stop the rest or lose what uv runs from it (#738).
FREE=200 UV_RUNNING=1 GO_RUNNING=1 disk_clean
test -e "$disk_home/.cache/uv/.lock"
test -e "$disk_home/Library/Caches/go-build/00/a"
test "$(cat "$disk_home/prunes")" = "$prunes"
rm -r "$disk_stubs"

# doctor --fix must report a login shell that the shell step would change, and leave it (#297).
sudo chsh -s /bin/sh "$(id -un)"
output=$(./scripts/doctor.sh wsl --fix 2>&1 || true)
grep -qF "The login shell is /bin/sh, not /bin/bash. Run mise run system." <<<"$output"
test "$(getent passwd "$(id -un)" | cut -d: -f7)" = /bin/sh

# A syntax slip in targets.toml makes the parser print nothing, so the installer must fail on it.
sed -i 's/^packages = \[/packages=[/' scripts/targets.toml
output=$(./scripts/install.sh wsl --step apt 2>&1 || true)
echo "$output"
grep -q "No packages for apt" <<<"$output"

# A failed Homebrew download, installer or environment must stop with the step that failed, before
# the packages and before bootstrap's clone. An installed brew must be used without a download (#37).
# The stubs log each call. curl prints $INSTALLER as the installer script, or fails as on a 404.
stubs=$(mktemp -d)
cat >"$stubs/curl" <<'STUB'
#!/bin/bash
echo "$*" >>"${0%/*}/curl.log"
[[ -n ${INSTALLER-} ]] || exit 22
printf '%s\n' "$INSTALLER"
STUB
cat >"$stubs/git" <<'STUB'
#!/bin/bash
echo "$*" >>"${0%/*}/git.log"
STUB
# A Mac without Command Line Tools.
printf '#!/bin/bash\nexit 2\n' >"$stubs/xcode-select"
chmod +x "$stubs"/*

# Usage: install_homebrew_with_stubs [PATH_PREFIX]
install_homebrew_with_stubs() {
  PATH="${1-}$stubs:/usr/bin:/bin" bash -c 'source scripts/lib/common.sh && source scripts/lib/packages.sh && install_homebrew' 2>&1
}

# Usage: expect_failure MESSAGE COMMAND...
expect_failure() {
  local message=$1 output
  shift
  if output=$("$@"); then
    echo "$output"
    echo "Expected $* to fail with: $message" >&2
    exit 1
  fi
  echo "$output"
  grep -qF "$message" <<<"$output"
}

# The bash that the Mac branch of bootstrap.sh runs in, on a new machine without ~/dotfiles.
bootstrap_on_new_mac() {
  HOME=$(mktemp -d) PATH="$stubs:/usr/bin:/bin" bash -c 'OSTYPE=darwin24 && source scripts/bootstrap.sh wsl' 2>&1
}

for run in install_homebrew_with_stubs bootstrap_on_new_mac; do
  INSTALLER='' expect_failure "Failed to download the Homebrew installer" "$run"
  INSTALLER='exit 3' expect_failure "The Homebrew installer failed" "$run"
done
INSTALLER=true expect_failure "brew is in neither /opt/homebrew/bin nor /usr/local/bin" install_homebrew_with_stubs
test "$(wc -l <"$stubs/curl.log")" = 5
test ! -e "$stubs/git.log"

# An installed brew outside PATH, whose shellenv fails and then works, and the same brew on PATH.
rm "$stubs/curl.log"
sudo mkdir -p /opt/homebrew/bin
sudo chown -R "$(id -un)" /opt/homebrew
printf '#!/bin/bash\nexit 1\n' >/opt/homebrew/bin/brew
chmod +x /opt/homebrew/bin/brew
expect_failure "Failed to read the Homebrew environment from brew shellenv" install_homebrew_with_stubs
cat >/opt/homebrew/bin/brew <<'STUB'
#!/bin/bash
echo 'export PATH="/opt/homebrew/bin:$PATH"'
STUB
install_homebrew_with_stubs
grep -q "Homebrew already installed" <<<"$(install_homebrew_with_stubs /opt/homebrew/bin:)"
test ! -e "$stubs/curl.log"
sudo rm -r /opt/homebrew
rm -r "$stubs"
