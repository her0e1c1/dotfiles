#!/usr/bin/env bats

# Runs as the user ci in the container that run.sh starts. The installer runs once, in setup_file.
# Each test then puts back what it changes, also when it fails, so no test depends on another.

# teardown runs the restore that each test defines, which ShellCheck does not see.
# shellcheck disable=SC2329

set -uo pipefail
bats_require_minimum_version 1.5.0

setup_file() {
  # bats puts its own commands first on PATH. The installer must see the PATH of a fresh machine.
  export PATH=$BATS_SAVED_PATH

  # The shell step has work to do only if the user starts with another login shell.
  test "$(login_shell)" = /bin/sh
  cp -R /src ~/dotfiles
  cd ~/dotfiles || return
  ./scripts/bootstrap.sh wsl
  cp .env "$BATS_FILE_TMPDIR/env"
}

setup() {
  cd ~/dotfiles || return
}

# A test that changes the machine redefines this to put it back.
restore() {
  :
}

teardown() {
  restore
}

login_shell() {
  getent passwd "$(id -un)" | cut -d: -f7
}

# Set the Git identity as a user does. Without one, the shell profile prints a warning and git commit
# fails.
set_identity() {
  printf 'TARGET=wsl\nGIT_USER_NAME=ci\n' >.env
  ./scripts/sync.sh --step dotfiles
}

# Put back the .env that bootstrap wrote, and the Git identity that sync made from another one.
restore_env() {
  cp "$BATS_FILE_TMPDIR/env" .env
  rm -f ~/.config/git/identity
}

# Usage: fresh_bash [NAME=VALUE...] bash ARGS...
# Starts Bash with a clean environment, as a new terminal does. A startup loop (#71) must fail
# the test, not hang until the job times out. An interactive Bash ignores SIGTERM, so send KILL.
fresh_bash() {
  timeout -s KILL 30 env -i HOME="$HOME" TERM=xterm "$@"
}

@test "bootstrap links the dotfiles" {
  test -L ~/.tmux.conf
}

@test "bootstrap changes the login shell of the user that ran it, through sudo" {
  test "$(login_shell)" = /bin/bash
}

@test "WSL skips Claude Code by default, and the claude-plugins step skips a machine without it" {
  fresh_bash bash -lc '! command -v claude'
  ./scripts/claude-plugins.sh check
}

# install only adds what is missing, and upgrade only updates what is installed. The image is older
# than the archive, so packages wait to be upgraded. install must leave each at its version, and
# upgrade must leave none. upgrade is how WSL leaves the mise it was first given: a mise from June
# 2026 made Tab after mise fail with "usage CLI not found".
@test "install leaves installed packages at their version, and upgrade updates them" {
  test -n "$(apt list --upgradable 2>/dev/null | tail -n +2)"
  # The archive can publish an update during the run, so compare versions, not the upgradable list.
  installed=$(dpkg-query -W)
  ./scripts/install.sh wsl
  diff <(echo "$installed") <(dpkg-query -W)
  mise run upgrade
  test -z "$(apt list --upgradable 2>/dev/null | tail -n +2)"
}

# Docker Desktop appends PATH lines to ~/.profile, so sync must remove an older ~/.profile link into the checkout (#289).
@test "sync removes an older ~/.profile link, so a tool that appends to it leaves the checkout alone" {
  restore() {
    rm -f ~/.profile
    mv "$BATS_TEST_TMPDIR/profile" ~/.profile
  }
  mv ~/.profile "$BATS_TEST_TMPDIR/profile"

  ln -s ~/dotfiles/home/.profile ~/.profile
  echo .profile >>~/.local/state/dotfiles/links
  ./scripts/sync.sh --step dotfiles
  test ! -L ~/.profile
  checkout_status=$(git status --porcelain)
  # shellcheck disable=SC2016
  echo 'export PATH="$PATH:/opt/docker-desktop/bin"' >>~/.profile
  test "$(git status --porcelain)" = "$checkout_status"
}

# Appending through a ~/.bash_profile link into the checkout made home/.bashrc source itself (#710).
@test "sync replaces a ~/.bash_profile link into the checkout, and leaves the checkout alone" {
  restore() {
    git checkout -q -- home/.bashrc
    mv "$BATS_TEST_TMPDIR/bash_profile" ~/.bash_profile
  }
  mv ~/.bash_profile "$BATS_TEST_TMPDIR/bash_profile"
  checkout_status=$(git status --porcelain)

  # The second one reaches the checkout through the link that sync made.
  for target in ~/dotfiles/home/.bashrc .bashrc; do
    ln -sfn "$target" ~/.bash_profile
    run ! ./scripts/doctor.sh wsl
    grep -qF "Linked into ~/dotfiles: ~/.bash_profile" <<<"$output"
    ./scripts/sync.sh wsl --step dotfiles
    test ! -L ~/.bash_profile
    test "$(cat ~/.bash_profile)" = "source ~/.bashrc"
    test "$(git status --porcelain)" = "$checkout_status"
  done
}

@test "sync adds one line to ~/.bash_profile, and keeps local lines and a link that points elsewhere" {
  restore() {
    rm -f ~/.bash_profile ~/shared_profile
    mv "$BATS_TEST_TMPDIR/bash_profile" ~/.bash_profile
  }
  mv ~/.bash_profile "$BATS_TEST_TMPDIR/bash_profile"

  # No newline at the end.
  printf '# local' >~/shared_profile
  ln -s shared_profile ~/.bash_profile
  ./scripts/sync.sh wsl --step dotfiles
  ./scripts/sync.sh wsl --step dotfiles
  test "$(readlink ~/.bash_profile)" = shared_profile
  test "$(cat ~/shared_profile)" = $'# local\nsource ~/.bashrc'
}

@test "the login shell runs the locked mise tools, both interactive and not" {
  for mode in -lc -lic; do
    # The inner shell expands the variables.
    # shellcheck disable=SC2016
    fresh_bash bash "$mode" 'for tool in btop chrome-devtools direnv fzf gh glow node rg tmux; do
      path=$(command -v "$tool") && [[ $path == "$HOME"/.local/share/mise/* ]] || { echo "$tool: ${path:-missing}"; exit 1; }
    done'
  done
}

# An untrusted mise.toml makes every mise shim fail, and an agent without a terminal cannot answer the
# trust question (#732).
@test "the mise tools run in the development checkout and its worktrees, but not in another repository" {
  restore() {
    rm -rf ~/repo/dotfiles ~/repo/other
  }
  mkdir -p ~/repo/dotfiles/.claude/worktrees/topic ~/repo/other
  for dir in dotfiles dotfiles/.claude/worktrees/topic other; do
    cp mise.toml ~/repo/"$dir"
  done

  for dir in dotfiles dotfiles/.claude/worktrees/topic; do
    mise -C ~/repo/"$dir" tasks </dev/null
    (cd ~/repo/"$dir" && fresh_bash bash -lc 'node --version' </dev/null)
  done
  run ! mise -C ~/repo/other tasks </dev/null
  grep -q "not trusted" <<<"$output"
}

@test "an interactive login shell loads the direnv hook" {
  fresh_bash bash -lic 'declare -F _direnv_hook'
}

@test "sync installs the chrome-devtools-cli skill" {
  test -f ~/.claude/skills/chrome-devtools-cli/SKILL.md
}

# Feed Readline real Tab and Shift-Tab sequences. fzf's filter selects a match
# without a terminal. Ctrl-a then prepends echo so the completed line is printed.
@test "Tab and Shift-Tab complete git, gh and mise tasks" {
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
}

# spy is a command without a completion file. It logs each run.
add_spy() {
  restore() {
    rm -f ~/.local/bin/spy
  }
  spy_log=$BATS_TEST_TMPDIR/spy.log
  printf '#!/bin/sh\necho "$*" >>%s\necho "  --loud  be loud"\n' "$spy_log" >~/.local/bin/spy
  chmod +x ~/.local/bin/spy
}

@test "plain Tab completes a file name without running the command" {
  add_spy
  output=$(printf 'spy AGENTS.m\t\001echo \n' | fresh_bash bash -li 2>/dev/null)
  echo "$output"
  grep -qx 'spy AGENTS.md' <<<"$output"
  test ! -e "$spy_log"
}

# Commands without a completion file complete from --help: npm subcommand options, yargs-style
# subcommands, and options after "-".
@test "Tab completes from --help for a command without a completion file" {
  add_spy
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
  # Proves that spy logs a run, which the plain Tab test relies on.
  test -e "$spy_log"
}

# A local script may ignore --help and do its work (#751). The names claude and npm also have
# completions of their own, which must not run a script of the same name.
@test "Tab does not run a script that is typed as a path" {
  add_spy
  local dir=$BATS_TEST_TMPDIR
  cp ~/.local/bin/spy "$dir/spy"
  cp ~/.local/bin/spy "$dir/claude"
  cp ~/.local/bin/spy "$dir/npm"
  output=$(
    {
      printf '%s/spy --lo\t\001echo \n' "$dir"
      printf '%s/claude mc\t\001echo \n' "$dir"
      printf '%s/npm install --lo\t\001echo \n' "$dir"
    } | fresh_bash bash -li 2>/dev/null
  )
  echo "$output"
  grep -qx "$dir/spy --lo" <<<"$output"
  grep -qx "$dir/claude mc" <<<"$output"
  grep -qx "$dir/npm install --lo" <<<"$output"
  test ! -e "$spy_log"
}

# docker_remove_all and other profile functions ignore --help and delete data (#729).
@test "Tab after - does not run a shell function" {
  calls=$BATS_TEST_TMPDIR/calls.log
  output=$(
    {
      printf 'wipe() { echo "wipe $*" >>%s; }\n' "$calls"
      printf 'wipe -\t\001echo \n'
      printf 'wipe typed\n'
    } | fresh_bash bash -li 2>/dev/null
  )
  echo "$output"
  grep -qx 'wipe -' <<<"$output"
  # The typed call proves that wipe logs a run.
  cat "$calls"
  test "$(cat "$calls")" = 'wipe typed'
}

# The profile's watch function loops forever, whatever its arguments are.
@test "Tab after watch - returns to the prompt, and watch completes the command it wraps" {
  output=$(
    {
      printf 'watch -\t\001echo \n'
      printf 'watch whoam\t\001echo \n'
      printf 'watch apt-get inst\t\001echo \n'
    } | fresh_bash bash -li 2>/dev/null
  )
  echo "$output"
  grep -qx 'watch -' <<<"$output"
  grep -qx 'watch whoami' <<<"$output"
  grep -qx 'watch apt-get install' <<<"$output"
}

# With no terminal, fzf filters the supplied paths in place of walking the tree.
@test "the path picker inserts the quoted paths at the cursor" {
  # shellcheck disable=SC2016 # The inner Bash expands these lines.
  output=$(printf '%s\n' \
    'export FZF_DEFAULT_OPTS="--filter=picker --no-sort"' \
    'READLINE_LINE="cp dest" READLINE_POINT=3' \
    'fzf_insert_paths < <(printf "%s\n" "picker file" "picker two")' \
    'echo "$READLINE_LINE"' | fresh_bash bash -li 2>/dev/null)
  echo "$output"
  grep -Fxq 'cp picker\ file picker\ two dest' <<<"$output"
}

@test "the path picker breaks ties by final name and then by input order" {
  # shellcheck disable=SC2016 # The inner Bash expands these lines.
  output=$(printf '%s\n' \
    'export FZF_DEFAULT_OPTS=--filter=auth' \
    'READLINE_LINE="ls " READLINE_POINT=3' \
    'fzf_insert_paths < <(printf "%s\n" repo/auth/backend repo/minimal/src/auth repo/core/src/auth)' \
    'echo "$READLINE_LINE"' | fresh_bash bash -li 2>/dev/null)
  echo "$output"
  grep -Fxq 'ls repo/minimal/src/auth repo/core/src/auth repo/auth/backend ' <<<"$output"
}

# --filter hides the query, so --select-1 checks it: fzf picks without a terminal only when the
# query matches one path.
@test "the path picker starts from the typed word" {
  # shellcheck disable=SC2016 # The inner Bash expands these lines.
  output=$(printf '%s\n' \
    'export FZF_DEFAULT_OPTS=--select-1' \
    'READLINE_LINE="cp --from=./my\ fi dest" READLINE_POINT=18' \
    'fzf_insert_paths < <(printf "%s\n" "my file" "my notes" "a file")' \
    'echo "${READLINE_LINE:0:READLINE_POINT}|${READLINE_LINE:READLINE_POINT}"' |
    fresh_bash bash -li 2>/dev/null)
  echo "$output"
  grep -Fxq 'cp --from=./my\ file | dest' <<<"$output"
}

# Both the configured locale and its character encoding must work in a fresh login shell.
@test "a login shell uses the UTF-8 locale" {
  # shellcheck disable=SC2016 # The inner Bash expands the variables.
  fresh_bash bash -lc 'test "$LANG" = C.UTF-8 && test "$(locale charmap 2>&1)" = UTF-8'
}

# Leaves a missing link, a link to a file that home/ no longer has, and a link that points outside
# ~/dotfiles.
break_links() {
  restore() {
    rm -rf home/.agents/gone ~/.agents/gone ~/.outside
    ./scripts/sync.sh wsl --step dotfiles
  }
  mkdir -p home/.agents/gone/a/b
  echo gone >home/.agents/gone/a/b/gone.txt
  ./scripts/sync.sh wsl --step dotfiles
  rm -r home/.agents/gone
  rm ~/.tmux.conf
  ln -s /gone ~/.outside
}

# doctor must fail on a missing link and on a link to a file that home/ no longer has, at any depth,
# and change neither.
@test "doctor fails on a missing link and a stale link, and changes neither" {
  break_links
  run ! ./scripts/doctor.sh wsl
  grep -q "Not linked: ~/.tmux.conf" <<<"$output"
  grep -q "Stale link: ~/.agents/gone/a/b/gone.txt" <<<"$output"
  test ! -e ~/.tmux.conf
  test -L ~/.agents/gone/a/b/gone.txt
}

# --fix must repair both, remove the folders that only held the link, and keep a link that points
# outside ~/dotfiles (#291). A local run copies a checkout with edits, which it cannot fix, so
# ignore the exit status.
@test "doctor --fix repairs a missing link and a stale link, and keeps a link that points elsewhere" {
  break_links
  run ./scripts/doctor.sh wsl --fix
  grep -qx "  removed: .agents/gone/a/b/gone.txt" <<<"$output"
  grep -qx "  removed: .agents/gone/" <<<"$output"
  test -L ~/.tmux.conf
  test ! -e ~/.agents/gone
  test -L ~/.outside

  run ./scripts/doctor.sh wsl
  grep -q "Checking wsl" <<<"$output"
  run -1 grep -E "Not linked|Stale link|Missing" <<<"$output"
}

# A build that fails after a pull leaves the old binary under the new sources.
@test "doctor --fix rebuilds the my binary when a source changed" {
  restore() {
    cp /src/my/command.go my/command.go
    ./scripts/sync.sh wsl --step my
  }
  sed -i 's/Short: "Search/Short: "Rebuilt. Search/' my/command.go
  run ! ./scripts/doctor.sh wsl
  grep -qF "Missing or outdated my binary" <<<"$output"

  run ./scripts/doctor.sh wsl --fix
  grep -qF "Fixing my..." <<<"$output"
  run -1 grep -F "my binary" <<<"${output##*Fixing my...}"
  run -0 fresh_bash bash -lc my
  grep -qF "Rebuilt. Search" <<<"$output"
}

# --fix cannot replace a directory where a link belongs, so it must report it and fail.
@test "doctor --fix reports a directory where a link belongs, and fails" {
  restore() {
    rm -rf ~/.tigrc
    ./scripts/sync.sh wsl --step dotfiles
  }
  rm ~/.tigrc
  mkdir ~/.tigrc
  run ! ./scripts/doctor.sh wsl --fix
  grep -q "is a directory" <<<"$output"
  grep -q "Problems left" <<<"$output"
}

# Usage: skill_becomes_directory. Replaces the skill link in home/ with a directory, as a pull can.
skill_becomes_directory() {
  restore() {
    git checkout -q -- home/.claude
    rm -rf ~/.claude/skills/dotfiles-confirm-typo
    ./scripts/sync.sh wsl --step dotfiles
  }
  rm home/.claude/skills/dotfiles-confirm-typo
  mkdir home/.claude/skills/dotfiles-confirm-typo
  echo "# Claude Code only" >home/.claude/skills/dotfiles-confirm-typo/SKILL.md
}

# The links that sync made must not stop it when a pull swaps a link and a directory (#753).
@test "sync follows a skill in home/ that changes from a link to a directory and back" {
  skill_becomes_directory
  run ! ./scripts/doctor.sh wsl
  grep -qxF "❌ Stale link: ~/.claude/skills/dotfiles-confirm-typo" <<<"$output"
  ./scripts/sync.sh wsl --step dotfiles
  test ! -L ~/.claude/skills/dotfiles-confirm-typo
  grep -qx "# Claude Code only" ~/.claude/skills/dotfiles-confirm-typo/SKILL.md

  rm -r home/.claude/skills/dotfiles-confirm-typo
  git checkout -q -- home/.claude
  ./scripts/sync.sh wsl --step dotfiles
  test "$(readlink ~/.claude/skills/dotfiles-confirm-typo)" = ~/dotfiles/home/.claude/skills/dotfiles-confirm-typo
}

@test "sync stops at a skill directory that holds a user's file, and keeps the file" {
  skill_becomes_directory
  ./scripts/sync.sh wsl --step dotfiles
  echo mine >~/.claude/skills/dotfiles-confirm-typo/notes.md
  rm -r home/.claude/skills/dotfiles-confirm-typo
  git checkout -q -- home/.claude
  run ! ./scripts/sync.sh wsl --step dotfiles
  grep -qF ".claude/skills/dotfiles-confirm-typo is a directory" <<<"$output"
  grep -qx mine ~/.claude/skills/dotfiles-confirm-typo/notes.md
}

# Older installers linked the whole ~/.claude/skills into the checkout. The sync must stop there
# instead of writing through that link into the repository.
@test "sync stops at a ~/.claude/skills link into the checkout, and works once it is gone" {
  restore() {
    rm -rf ~/.claude/skills
    mv "$BATS_TEST_TMPDIR/skills" ~/.claude/skills
  }
  mv ~/.claude/skills "$BATS_TEST_TMPDIR/skills"

  repo_link=$(readlink .claude/skills/dotfiles-confirm-typo)
  ln -s ~/dotfiles/.claude/skills ~/.claude/skills
  run ! ./scripts/sync.sh wsl --step dotfiles
  grep -q "is a link into" <<<"$output"
  test "$(readlink .claude/skills/dotfiles-confirm-typo)" = "$repo_link"
  rm ~/.claude/skills
  ./scripts/sync.sh wsl --step dotfiles
  test -L ~/.claude/skills/dotfiles-confirm-typo
}

# Read every item on a line, without interpreting quoted strings or brackets in comments.
@test "the targets.toml parser reads every item and skips comments" {
  cat >"$BATS_TEST_TMPDIR/targets.toml" <<'TOML'
[test]
sync = ["dotfiles", "vscode"]
packages = [
  "git", "tmux", # "not a package" ]
  "fzf",
]
TOML
  output=$(SCRIPTS_DIR="$BATS_TEST_TMPDIR" bash -c 'source scripts/lib/common.sh; config_array test sync; config_packages test')
  echo "$output"
  test "$output" = $'dotfiles\nvscode\ngit\ntmux\nfzf'
}

# A .env made from .env.example has only a commented TARGET, so sync must save the target it ran
# with (#430).
@test "sync saves its target in a .env made from .env.example" {
  restore() {
    restore_env
  }
  cp .env.example .env
  ./scripts/sync.sh wsl --step dotfiles
  grep -qx TARGET=wsl .env
}

# Windows editors save .env with CRLF line endings. Sync must fill an empty TARGET=, resolve it on
# the next run (#461), and read every value without the CR (#485).
@test "sync reads and fills a .env with CRLF line endings" {
  restore() {
    restore_env
  }
  printf '%s\r\n' TARGET= GIT_USER_NAME=ci >.env
  ./scripts/sync.sh wsl --step dotfiles
  ./scripts/sync.sh --step dotfiles
  test "$(git config --global --includes user.name)" = ci
}

# An interactive login shell prints nothing once sync wrote the Git identity (#349). Without a
# terminal, bash -i reports that it has no job control, so drop those two lines.
@test "an interactive login shell prints nothing once the Git identity is set" {
  restore() {
    restore_env
  }
  set_identity
  test "$(git config --global --includes user.name)" = ci
  output=$(fresh_bash bash -lic true 2>&1 </dev/null)
  output=$(grep -vE 'cannot set terminal process group|no job control in this shell' <<<"$output" || true)
  echo "$output"
  test -z "$output"
}

@test "a fresh WSL shell can clean duplicate history at startup" {
  local file="$BATS_TEST_TMPDIR/history"
  test -x ~/dotfiles/my/bin/my
  printf '%s\n' 'echo one' 'echo two' 'echo one' >"$file"
  fresh_bash HISTFILE="$file" bash -lic true </dev/null
  diff -u <(printf '%s\n' 'echo two' 'echo one') "$file"
  run -0 fresh_bash HISTFILE="$file" bash -lc 'cd / && my ch list two'
  test "$output" = "echo two"
}

# A prompt hook set before the shell profile runs, as Terminal.app sets one, must survive (#470).
# PROMPT_COMMAND runs at each prompt, so an interactive shell reads the check from stdin.
@test "a prompt hook set before the shell profile survives" {
  # The inner shell expands the variable.
  # shellcheck disable=SC2016
  output=$(fresh_bash PROMPT_COMMAND=outer_hook bash -li 2>&1 <<<'echo "hooks: $PROMPT_COMMAND"')
  echo "$output"
  grep -q 'hooks: .*outer_hook' <<<"$output"
}

# Bash expands PS1 again at each prompt, so a branch name that holds a command substitution must
# show as text and not run (#730). Git forbids spaces in branch names, so the name uses ${IFS}.
@test "the prompt shows a command substitution in a branch name as text" {
  prompt_repo=$BATS_TEST_TMPDIR/repo
  # shellcheck disable=SC2016
  git init -q -b 'p$(touch${IFS}ran)' "$prompt_repo"
  output=$(fresh_bash bash -li 2>&1 <<<"cd '$prompt_repo'")
  echo "$output"
  test ! -e "$prompt_repo/ran"
  # shellcheck disable=SC2016
  grep -qF 'p$(touch${IFS}ran)' <<<"$output"
}

# An interactive shell runs mise activate, which takes the mise shims out of PATH, so check a
# non-interactive shell too.
@test "a shell started from a login shell has no duplicate PATH entries" {
  restore() {
    restore_env
  }
  set_identity
  for inner in 'bash -lic' 'bash -lc'; do
    path=$(fresh_bash bash -lic "$inner 'printenv PATH'" 2>/dev/null </dev/null)
    echo "$inner: $path"
    test -z "$(tr : '\n' <<<"$path" | sort | uniq -d)"
  done
}

# The vscode step copies settings to VS Code for Windows, found through WSL interop, which these
# stubs stand in for. It must keep a settings file that differs, which holds settings changed in
# VS Code itself, and copy the file once it is gone (#313, #130).
stub_vscode_on_windows() {
  interop=$BATS_TEST_TMPDIR/interop
  vscode_settings=$BATS_TEST_TMPDIR/appdata/Code/User/settings.json
  mkdir -p "$interop" "$(dirname "$vscode_settings")"
  cat >"$interop/cmd.exe" <<STUB
#!/bin/sh
printf '%s\r\n' '$BATS_TEST_TMPDIR/appdata'
STUB
  cat >"$interop/wslpath" <<'STUB'
#!/bin/sh
echo "$2"
STUB
  chmod +x "$interop/cmd.exe" "$interop/wslpath"
}

@test "the vscode step keeps a settings file that differs" {
  stub_vscode_on_windows
  echo '{"editor.fontSize": 20}' >"$vscode_settings"
  PATH="$interop:$PATH" ./scripts/sync.sh wsl --step vscode
  test "$(cat "$vscode_settings")" = '{"editor.fontSize": 20}'
}

@test "the vscode step copies a missing settings file, and doctor accepts the copy" {
  stub_vscode_on_windows
  PATH="$interop:$PATH" ./scripts/sync.sh wsl --step vscode
  test ! -L "$vscode_settings"
  cmp config/vscode/settings.json "$vscode_settings"
  PATH="$interop:$PATH" run ./scripts/doctor.sh wsl
  grep -q "Checking wsl" <<<"$output"
  run -1 grep -F 'Not copied' <<<"$output"
}

# Serves test/app from a local repository in place of github.com, and lists it in .env. $seed is a
# clone to push from.
serve_test_app() {
  restore() {
    rm -rf ~/repo
    restore_env
  }
  remotes=$BATS_TEST_TMPDIR/remotes
  app=~/repo/app
  seed=$BATS_TEST_TMPDIR/seed
  export GIT_CONFIG_COUNT=1 GIT_CONFIG_KEY_0="url.$remotes/.insteadOf" GIT_CONFIG_VALUE_0=https://github.com/
  set_identity
  echo REPOSITORIES=test/app >>.env
  git init -q --bare -b master "$remotes/test/app.git"
  git clone -q "$remotes/test/app.git" "$seed"
  printf '1\n2\n3\n4\n5\n' >"$seed/a"
  git -C "$seed" add a
  push_stale_commit first
}

# The date makes a branch at the commit stale.
stale_date=2020-01-01T00:00:00Z

# Usage: push_stale_commit MESSAGE
push_stale_commit() {
  GIT_AUTHOR_DATE=$stale_date GIT_COMMITTER_DATE=$stale_date git -C "$seed" commit -qam "$1"
  git -C "$seed" push -q origin master
}

@test "sync clones a listed repository, and doctor reports it until then" {
  serve_test_app
  run ./scripts/doctor.sh wsl
  grep -q "Not cloned: test/app" <<<"$output"
  ./scripts/sync.sh wsl --step repositories
  test "$(git -C "$app" config --get remote.origin.url)" = https://github.com/test/app.git
  run ./scripts/doctor.sh wsl
  grep -q "Checking wsl" <<<"$output"
  run -1 grep "Not cloned" <<<"$output"
}

# The sync must fast-forward the clone and keep an uncommitted edit in a file that the incoming
# commit also changes (#495).
@test "sync fast-forwards a clone and keeps an uncommitted edit" {
  serve_test_app
  ./scripts/sync.sh wsl --step repositories
  sed -i 1s/1/one/ "$seed/a"
  push_stale_commit second
  sed -i 5s/5/five/ "$app/a"
  ./scripts/sync.sh wsl --step repositories
  test "$(git -C "$app" log -1 --format=%s)" = second
  test "$(sed -n 1p "$app/a")" = one
  test "$(sed -n 5p "$app/a")" = five
}

# When the edit and the incoming commit change the same line, the pull leaves conflict markers and
# still succeeds. The clone's sync task must not run on those files, the edit must stay in the stash,
# and the next clone must still sync (#672).
@test "sync skips the sync task of a clone whose edit conflicts, and syncs the next clone" {
  serve_test_app
  export MISE_TRUSTED_CONFIG_PATHS=~/repo
  printf '[tasks.sync]\nrun = "echo ran >>.git/synced"\n' >"$seed/mise.toml"
  git -C "$seed" add mise.toml
  push_stale_commit task
  git clone -q --bare "$remotes/test/app.git" "$remotes/test/other.git"
  echo REPOSITORIES=test/app,test/other >>.env
  ./scripts/sync.sh wsl --step repositories

  sed -i 1s/1/upstream/ "$seed/a"
  push_stale_commit second
  sed -i 1s/1/mine/ "$app/a"
  rm "$app/.git/synced" ~/repo/other/.git/synced
  # The second run finds the conflict that the first one left.
  for _ in 1 2; do
    run ! ./scripts/sync.sh wsl --step repositories
    grep -qF "$app has unresolved conflicts" <<<"$output"
    grep -qx a <<<"$output"
    grep -qF "Failed to sync: test/app" <<<"$output"
    test ! -e "$app/.git/synced"
    test -e ~/repo/other/.git/synced
    test "$(git -C "$app" status --short a)" = "UU a"
    test "$(git -C "$app" show 'stash@{0}:a' | sed -n 1p)" = mine
  done

  echo mine >"$app/a"
  git -C "$app" add a
  ./scripts/sync.sh wsl --step repositories
  test -e "$app/.git/synced"
}

# Makes every checkout one that clean can fetch: a clone of test/app with two stale commits, and
# ~/dotfiles with a remote. A pull request build has a detached HEAD, and master must point at it.
prepare_clean() {
  serve_test_app
  cp -a .git "$BATS_TEST_TMPDIR/dotfiles.git"
  restore() {
    rm -rf ~/repo .git
    mv "$BATS_TEST_TMPDIR/dotfiles.git" .git
    restore_env
  }

  sed -i 1s/1/one/ "$seed/a"
  push_stale_commit second
  # The cloned branch is stale only if its reflog entry is old too.
  GIT_COMMITTER_DATE=$stale_date ./scripts/sync.sh wsl --step repositories

  local dotfiles_remote=$remotes/her0e1c1/dotfiles.git
  git clone -q --bare . "$dotfiles_remote"
  git -C "$dotfiles_remote" update-ref refs/heads/master HEAD
  git -C "$dotfiles_remote" symbolic-ref HEAD refs/heads/master
  git remote set-url origin https://github.com/her0e1c1/dotfiles.git
  git fetch -q origin
  git remote set-head origin master

  # The branch cleaner asks gh for open pull requests, which needs a GitHub login and would query the
  # real test/app. An exported function reports none to clean-repositories.sh, and wins over the gh
  # that the shell profile puts first on PATH.
  gh() { :; }
  export -f gh
}

# clean must save tracked and untracked changes in the stash, leave ignored files, and delete a stale
# branch, but keep the default branch while another branch is checked out, even though it is stale
# too (#340, #719).
@test "clean stashes changes and deletes a stale branch, but keeps ignored files and the default branch" {
  prepare_clean
  sed -i 5s/5/five/ "$app/a"
  GIT_COMMITTER_DATE=$stale_date git -C "$app" branch stale HEAD~1
  git -C "$app" switch -qc work
  echo .env >>"$app/.git/info/exclude"
  echo draft >"$app/draft"
  echo secret >"$app/.env"
  ./scripts/clean-repositories.sh
  test -z "$(git -C "$app" status --porcelain)"
  test "$(git -C "$app" show 'stash@{0}:a' | sed -n 5p)" = five
  test "$(git -C "$app" show 'stash@{0}^3:draft')" = draft
  test "$(cat "$app/.env")" = secret
  git -C "$app" show-ref -q --verify refs/heads/master
  run -1 git -C "$app" show-ref -q --verify refs/heads/stale
}

# In the middle of a rebase or merge with resolved conflicts, clean must leave the clone and its
# stale branches alone, so that the operation can still be finished, and clean the next clone (#727).
@test "clean leaves a clone in the middle of a rebase or merge alone, and cleans the next clone" {
  prepare_clean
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
    run -0 ./scripts/clean-repositories.sh
    grep -qF "Left $app alone, because a $operation is in progress." <<<"$output"
    test "$(git -C ~/repo/other show 'stash@{0}:a' | tail -n 1)" = "$operation"
    git -C "$app" show-ref -q --verify refs/heads/stale
    GIT_EDITOR=true git -C "$app" "$operation" --continue
    test "$(git -C "$app" show "$operation:a" | head -n 1)" = both
  done
  test "$(git -C "$app" log --format=%s master..rebase)" = rebase
  test "$(git -C "$app" rev-parse merge^2)" = "$(git -C "$app" rev-parse master)"
}

# The same goes for the stale branches of ~/dotfiles.
@test "clean keeps the stale branches of ~/dotfiles until its merge ends" {
  prepare_clean
  GIT_COMMITTER_DATE=$stale_date git branch stale "$(GIT_AUTHOR_DATE=$stale_date GIT_COMMITTER_DATE=$stale_date git commit-tree -m stale 'HEAD^{tree}')"
  git rev-parse HEAD >.git/MERGE_HEAD
  ./scripts/clean-repositories.sh
  git show-ref -q --verify refs/heads/stale
  rm .git/MERGE_HEAD
  ./scripts/clean-repositories.sh
  run -1 git show-ref -q --verify refs/heads/stale
}

# mise run clean must stash ~/dotfiles, then run every step even when one fails, and fail at the end
# (#737). It runs in a home whose steps are stubs that log their arguments and fail when $FAIL names
# them.
make_clean_home() {
  clean_home=$BATS_TEST_TMPDIR/home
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
  git -C "$clean_home/dotfiles" -c user.name=ci -c user.email=ci@example.com commit -qm first
}

# Usage: [FAIL=SCRIPT] run_clean [--force]
run_clean() {
  rm -f "$clean_home/steps"
  HOME=$clean_home MISE_TRUSTED_CONFIG_PATHS=~/dotfiles mise -C ~/dotfiles run clean "$@"
}

# Usage: expect_steps DISK_CLEAN_COMMAND
expect_steps() {
  diff - "$clean_home/steps" <<<$'doctor.sh --fix\nclean-repositories.sh\n'"$1"
}

@test "mise run clean changes nothing on an unknown option" {
  make_clean_home
  echo draft >"$clean_home/dotfiles/draft"
  run ! run_clean --bogus
  test -e "$clean_home/dotfiles/draft"
  test ! -e "$clean_home/steps"
}

@test "mise run clean stashes ~/dotfiles and runs every step, and --force always cleans the disk" {
  make_clean_home
  echo draft >"$clean_home/dotfiles/draft"
  run_clean
  expect_steps 'disk-clean.sh --if-low'
  test ! -e "$clean_home/dotfiles/draft"
  test "$(git -C "$clean_home/dotfiles" show 'stash@{0}^3:draft')" = draft
  run_clean --force
  expect_steps disk-clean.sh
}

@test "mise run clean runs the other steps when one fails, and fails at the end" {
  make_clean_home
  for script in doctor clean-repositories disk-clean; do
    FAIL=$script.sh run ! run_clean
    expect_steps 'disk-clean.sh --if-low'
  done
}

# A merge in progress keeps its changes, and the other steps still run (#727).
@test "mise run clean does not stash ~/dotfiles in the middle of a merge" {
  make_clean_home
  git -C "$clean_home/dotfiles" rev-parse HEAD >"$clean_home/dotfiles/.git/MERGE_HEAD"
  echo draft >"$clean_home/dotfiles/draft"
  run_clean
  expect_steps 'disk-clean.sh --if-low'
  test -e "$clean_home/dotfiles/draft"
}

# Nothing may run on changes that the stash could not save.
@test "mise run clean runs no step when the stash fails" {
  make_clean_home
  echo draft >"$clean_home/dotfiles/draft"
  touch "$clean_home/dotfiles/.git/index.lock"
  run ! run_clean
  test ! -e "$clean_home/steps"
}

# disk-clean must spare the caches and images while enough space is free with --if-low, and always
# clean without it (#747). uname, df, lsof and docker are stubs, so the macOS cleanup runs here.
stub_macos_disk() {
  disk_stubs=$BATS_TEST_TMPDIR/stubs
  mkdir "$disk_stubs"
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
  local label
  label=$(sed -n 's/^LABEL \(.*\)=true$/\1/p' neovim/Dockerfile)
  test -n "$label"
  prunes="system prune --all --force --filter label!=$label
volume prune --force"
}

# Makes a new home, disk_home, with a filled Go and uv cache.
fill_caches() {
  disk_home=$(mktemp -d)
  mkdir -p "$disk_home/Library/Caches/go-build/00" "$disk_home/.cache/uv"
  touch "$disk_home/Library/Caches/go-build/00/a" "$disk_home/.cache/uv/.lock"
}

# Usage: FREE=GIB [UV_RUNNING=1] disk_clean [--if-low]
disk_clean() {
  HOME=$disk_home PATH="$disk_stubs:$PATH" ./scripts/disk-clean.sh "$@"
}

expect_cleaned() {
  test ! -e "$disk_home/Library/Caches/go-build"
  test ! -e "$disk_home/.cache/uv"
  test "$(cat "$disk_home/prunes")" = "$prunes"
}

@test "disk-clean deletes nothing on an unknown option" {
  stub_macos_disk
  fill_caches
  FREE=10 run ! disk_clean --bogus
  test -e "$disk_home/.cache/uv/.lock"
}

@test "disk-clean --if-low deletes nothing while enough space is free" {
  stub_macos_disk
  fill_caches
  FREE=200 run -0 disk_clean --if-low
  grep -F '200 GiB is free' <<<"$output"
  test -e "$disk_home/Library/Caches/go-build/00/a"
  test -e "$disk_home/.cache/uv/.lock"
  test ! -e "$disk_home/prunes"
}

@test "disk-clean cleans when space is low, and always without --if-low" {
  stub_macos_disk
  fill_caches
  FREE=10 disk_clean --if-low
  expect_cleaned
  fill_caches
  FREE=200 disk_clean
  expect_cleaned
}

# A cache that a program is using must not stop the rest or lose what uv runs from it (#738).
@test "disk-clean keeps a cache that a program is using, and does the rest" {
  stub_macos_disk
  fill_caches
  # rm cannot delete a file from a read-only directory, as when go build adds files while it runs.
  chmod a-w "$disk_home/Library/Caches/go-build/00"
  FREE=200 UV_RUNNING=1 disk_clean
  test -e "$disk_home/.cache/uv/.lock"
  test -e "$disk_home/Library/Caches/go-build/00/a"
  test "$(cat "$disk_home/prunes")" = "$prunes"
}

# doctor --fix must report a login shell that the shell step would change, and leave it (#297).
@test "doctor --fix reports another login shell and leaves it" {
  shell=$(login_shell)
  restore() {
    sudo chsh -s "$shell" "$(id -un)"
  }
  sudo chsh -s /bin/sh "$(id -un)"
  run ./scripts/doctor.sh wsl --fix
  grep -qF "The login shell is /bin/sh, not /bin/bash. Run mise run system." <<<"$output"
  test "$(login_shell)" = /bin/sh
}

# A syntax slip in targets.toml makes the parser print nothing, so the installer must fail on it.
@test "install fails on a syntax slip in targets.toml" {
  restore() {
    cp /src/scripts/targets.toml scripts/targets.toml
  }
  sed -i 's/^packages = \[/packages=[/' scripts/targets.toml
  run ! ./scripts/install.sh wsl --step apt
  grep -q "No packages for apt" <<<"$output"
}

# A failed Homebrew download, installer or environment must stop with the step that failed, before
# the packages and before bootstrap's clone. An installed brew must be used without a download (#37).
# The stubs log each call. curl prints $INSTALLER as the installer script, or fails as on a 404.
stub_new_mac() {
  stubs=$BATS_TEST_TMPDIR/stubs
  mkdir "$stubs"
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
}

# Usage: install_homebrew_with_stubs [PATH_PREFIX]
install_homebrew_with_stubs() {
  PATH="${1-}$stubs:/usr/bin:/bin" bash -c 'source scripts/lib/common.sh && source scripts/lib/packages.sh && install_homebrew'
}

# The bash that the Mac branch of bootstrap.sh runs in, on a new machine without ~/dotfiles.
bootstrap_on_new_mac() {
  HOME=$(mktemp -d) PATH="$stubs:/usr/bin:/bin" bash -c 'OSTYPE=darwin24 && source scripts/bootstrap.sh wsl'
}

@test "a failed Homebrew download stops the brew step and bootstrap" {
  stub_new_mac
  for step in install_homebrew_with_stubs bootstrap_on_new_mac; do
    INSTALLER='' run ! "$step"
    grep -qF "Failed to download the Homebrew installer" <<<"$output"
  done
  test "$(wc -l <"$stubs/curl.log")" = 2
  test ! -e "$stubs/git.log"
}

@test "a failed Homebrew installer stops the brew step and bootstrap" {
  stub_new_mac
  for step in install_homebrew_with_stubs bootstrap_on_new_mac; do
    INSTALLER='exit 3' run ! "$step"
    grep -qF "The Homebrew installer failed" <<<"$output"
  done
  test "$(wc -l <"$stubs/curl.log")" = 2
  test ! -e "$stubs/git.log"
}

@test "a Homebrew installer that leaves no brew stops the brew step" {
  stub_new_mac
  INSTALLER=true run ! install_homebrew_with_stubs
  grep -qF "brew is in neither /opt/homebrew/bin nor /usr/local/bin" <<<"$output"
  test "$(wc -l <"$stubs/curl.log")" = 1
}

# An installed brew outside PATH, whose shellenv fails and then works, and the same brew on PATH.
@test "an installed brew is used without a download, and its failed shellenv stops the brew step" {
  restore() {
    sudo rm -rf /opt/homebrew
  }
  stub_new_mac
  sudo mkdir -p /opt/homebrew/bin
  sudo chown -R "$(id -un)" /opt/homebrew
  printf '#!/bin/bash\nexit 1\n' >/opt/homebrew/bin/brew
  chmod +x /opt/homebrew/bin/brew
  run ! install_homebrew_with_stubs
  grep -qF "Failed to read the Homebrew environment from brew shellenv" <<<"$output"
  cat >/opt/homebrew/bin/brew <<'STUB'
#!/bin/bash
echo 'export PATH="/opt/homebrew/bin:$PATH"'
STUB
  install_homebrew_with_stubs
  run -0 install_homebrew_with_stubs /opt/homebrew/bin:
  grep -q "Homebrew already installed" <<<"$output"
  test ! -e "$stubs/curl.log"
}

# On a new Mac, bootstrap.sh starts sync without Homebrew's PATH. Every sync step must find it, or
# the claude-plugins step skips the claude that the cask step just installed.
@test "each sync step finds the commands that Homebrew installed" {
  restore() {
    sudo rm -rf /opt/homebrew
  }
  sudo mkdir -p /opt/homebrew/bin
  sudo chown -R "$(id -un)" /opt/homebrew
  printf '#!/bin/bash\necho "claude $*"\n' >/opt/homebrew/bin/claude
  chmod +x /opt/homebrew/bin/claude
  PATH=/usr/bin:/bin run -0 ./scripts/sync.sh wsl --step claude-plugins
  grep -q '^claude plugin install' <<<"$output"
}

# Homebrew fails a cask whose app is already there, unless --adopt takes the app over (#731).
@test "the cask step takes over an app that was installed by hand, and does not overwrite it" {
  stubs=$BATS_TEST_TMPDIR/stubs
  mkdir "$stubs"
  cat >"$stubs/brew" <<'STUB'
#!/bin/bash
echo "$*" >"${0%/*}/brew.log"
[[ " $* " == *" --adopt "* ]] || { echo "Error: It seems there is already an App" >&2; exit 1; }
STUB
  chmod +x "$stubs/brew"
  PATH="$stubs:$PATH" bash -c 'source scripts/lib/steps.sh && install_brew_casks'
  grep -qw google-chrome "$stubs/brew.log"
  run ! grep -qw -e --force "$stubs/brew.log"
}
