#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir -p "$HOME/bin" "$HOME/.config/my"
  cd -- "$HOME" || return
  HOME=$(pwd -P)
  export PATH="$HOME/bin:$PATH"
  cat >bin/fzf <<'SH'
#!/bin/bash
printf '%s\n' "$@" >"$HOME/args"
cat >"$HOME/candidates"
[[ -f "$HOME/selection" ]] || exit 130
cat "$HOME/selection"
SH
  cat >bin/pbcopy <<'SH'
#!/bin/bash
cat >"$HOME/clipboard"
SH
  chmod +x bin/{fzf,pbcopy}
  root="$HOME/my repo"
  git init -q -b main "$root"
  git -C "$root" -c user.name=test -c user.email=test@example.org commit -qm initial --allow-empty
}

destination() {
  # shellcheck disable=SC2016
  bash -c 'eval "$("$0" init bash)" && my go "$@" >/dev/null && pwd -P' "$my" "$@"
}

@test "my go deduplicates roots, skips stale paths and navigates outside Git" {
  mkdir "$root/src"
  printf '%s\n' "$root/src" "$root" "$root/gone" "$root/src" >.config/my/dirs
  run -130 "$my" go my repo
  grep -Fxq 'my repo' args
  cmp <(printf '[repo] main  clean\t%s\0[dir]\t%s/src' "$root" "$root") candidates
  printf '\0[repo] main  clean\t%s\0' "$root" >selection
  run -0 destination
  [[ $output == "$root" ]]
  printf '\0[dir]\t%s/src\0' "$root" >selection
  run -0 destination
  [[ $output == "$root/src" ]]
  cd "$root" || return
  mv "$HOME/selection" "$HOME/previous"
  run -130 "$my" go
  cmp <(printf '[dir]\t%s/src' "$root") "$HOME/candidates"
  cd src || return
  run -130 "$my" go
  cmp <(printf '[repo] main  clean\t%s' "$root") "$HOME/candidates"
}

@test "my go opens a recent file with spaces and rejects forged selections and keys" {
  touch first 'my notes'
  printf '%s\n' "$HOME/first" "$HOME/gone" "$HOME/my notes" >.config/my/files
  printf '\0[file]\t%s/gone\0' "$HOME" >selection
  run -1 "$my" go
  [[ $output == 'Unexpected selection from fzf.' ]]
  printf 'ctrl-x\0[file]\t%s/my notes\0' "$HOME" >selection
  run -1 "$my" go
  [[ $output == 'Unexpected selection from fzf.' ]]
  printf '\0[file]\t%s/my notes\0' "$HOME" >selection
  EDITOR="echo" run -0 "$my" go
  [[ $output == "$HOME/my notes" ]]
  [[ $(head -1 .config/my/files) == "$HOME/my notes" ]]
}

@test "my go offers a checked out branch once, switches local branches and enters linked worktrees" {
  cd "$root" || return
  git switch -qc topic
  git worktree add -qb linked "$HOME/side tree"
  printf '%s\n' "$HOME/side tree" >"$HOME/.config/my/dirs"
  run -130 "$my" go
  [[ $(git branch --show-current) == topic ]]
  cmp <(printf '[wt] linked  clean\t%s/side tree\0[branch]\tmain' "$HOME") "$HOME/candidates"
  printf '\0[branch]\tmain\0' >"$HOME/selection"
  run -0 "$my" go
  [[ $(git branch --show-current) == main ]]
  printf '\0[wt] linked  clean\t%s/side tree\0' "$HOME" >"$HOME/selection"
  run -0 destination
  [[ $output == "$HOME/side tree" ]]
}

@test "my go lists worktrees once per repository and keeps visit order from a linked checkout" {
  git -C "$root" switch -qc topic
  git -C "$root" worktree add -qb linked "$HOME/linked"
  git -C "$root" worktree add -q --detach "$HOME/review"
  git init -qb main other
  printf '%s\n' "$HOME/review" "$HOME/other" "$root" >.config/my/dirs
  export real_git
  real_git=$(command -v git)
  cat >bin/git <<'SH'
#!/bin/bash
if [[ " $* " == *" worktree list "* ]]; then
  echo list >>"$HOME/lists"
fi
exec "$real_git" "$@"
SH
  chmod +x bin/git
  cd linked || return
  run -130 "$my" go
  cmp <(printf '[wt] (detached)  clean\t%s/review\0[repo] main  clean\t%s/other\0[repo] topic  clean\t%s\0[branch]\tmain' "$HOME" "$HOME" "$root") "$HOME/candidates"
  diff -u <(printf 'list\nlist\n') "$HOME/lists"
}

@test "my go --here handles a newline in the current repository path" {
  local repo="$HOME/"$'two\nlines\n'
  mv "$root" "$repo"
  cd "$repo" || return
  git worktree add -qb linked "$HOME/side"
  run -130 "$my" go --here
  cmp <(printf '[wt] linked  clean\t%s/side' "$HOME") "$HOME/candidates"
}

@test "my go --here lists worktrees, directories, files and branches in order but excludes other and nested repositories" {
  run -1 "$my" go --here
  [[ $output == *"inside a Git worktree"* && ! -e args ]]
  git -C "$root" worktree add -q --detach "$HOME/pr-42"
  git init -q "$root/nested"
  git init -q "$root-other"
  mkdir "$root/src" "$HOME/pr-42/lib"
  touch "$HOME/pr-42/lib/ok" "$root/nested/excluded" "$root-other/excluded"
  ln -s "$root-other/excluded" "$root/src/link"
  git -C "$root" switch -qc idle
  git -C "$root" switch -q main
  printf '%s\n' "$root/src" "$root/nested" "$root-other" >.config/my/dirs
  printf '%s\n' "$root/src/link" "$root/nested/excluded" "$root-other/excluded" "$HOME/pr-42/lib/ok" >.config/my/files
  cd "$root" || return
  run -130 "$my" g --here
  cmp <(printf '[wt] (detached)  dirty (1)\t%s/pr-42\0[dir]\t%s/src\0[file]\t%s/pr-42/lib/ok\0[branch]\tidle' "$HOME" "$root" "$HOME") "$HOME/candidates"
  printf '\0[wt] (detached)  dirty (1)\t%s/pr-42\0' "$HOME" >"$HOME/selection"
  run -0 destination --here
  [[ $output == "$HOME/pr-42" ]]
}

@test "my go --dirty finds staged, unstaged and untracked changes but skips ignored files" {
  git -C "$root" worktree add -qb feature "$HOME/feature"
  echo .env >>"$root/.git/info/exclude"
  touch "$HOME/feature/.env"
  echo "$root" >.config/my/dirs
  run -1 "$my" go --dirty
  [[ $output == *"no other dirty worktrees"* && ! -e args ]]
  touch "$HOME/feature/new" "$HOME/feature/staged"
  git -C "$HOME/feature" add staged
  git init -qb other "$HOME/other"
  touch "$HOME/other/test"
  echo "$HOME/other" >>.config/my/dirs
  run -130 "$my" go --dirty
  cmp <(printf '[repo] other  dirty (1)\t%s/other\0[wt] feature  dirty (2)\t%s/feature' "$HOME" "$HOME") candidates
  cd "$root" || return
  git -C "$HOME/feature" -c user.name=test -c user.email=test@example.org commit -qm sample
  mv "$HOME/feature/new" "$HOME/feature/staged"
  echo change >>"$HOME/feature/staged"
  run -130 "$my" go --here --dirty
  cmp <(printf '[wt] feature  dirty (1)\t%s/feature' "$HOME") "$HOME/candidates"
}

@test "my go uses Ctrl-V for previews and leaves Ctrl-P to fzf" {
  echo "$root" >.config/my/dirs
  run -130 "$my" go
  grep -Fx 'ctrl-v:toggle-preview' args
  grep -F 'Ctrl-V: preview' args
  run ! grep -Fi 'ctrl-p:' args
}

@test "Ctrl-Y copies the raw path or branch without changing directory, checkout or file history" {
  cd "$root" || return
  git switch -qc topic
  local path="$HOME/"$'side\ttree'
  git worktree add -qb linked "$path"
  printf 'ctrl-y\0[wt] linked  clean\t%s\0' "$path" >"$HOME/selection"
  run -0 destination
  [[ $output == "$root" ]]
  cmp <(printf '%s' "$path") "$HOME/clipboard"
  grep -Fx 'ctrl-y' "$HOME/args"
  printf 'ctrl-y\0[branch]\tmain\0' >"$HOME/selection"
  run -0 "$my" go
  cmp <(printf main) "$HOME/clipboard"
  [[ $(git branch --show-current) == topic && ! -e "$HOME/.config/my/files" ]]
}
