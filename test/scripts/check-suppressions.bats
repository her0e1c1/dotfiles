#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME=$BATS_TEST_TMPDIR/home GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  export GIT_AUTHOR_NAME=test GIT_AUTHOR_EMAIL=test@example.org GIT_COMMITTER_NAME=test GIT_COMMITTER_EMAIL=test@example.org
  check=$BATS_TEST_DIRNAME/../../scripts/check-suppressions.sh
  git init -q -b master "$BATS_TEST_TMPDIR/repo"
  cd "$BATS_TEST_TMPDIR/repo" || return
}

@test "a suppression fails with its place, its text, and the fix" {
  directive='# shellcheck dis''able=SC2086'
  printf 'echo a\n  echo b %s\n' "$directive" >new.sh
  git add new.sh
  run -1 "$check"
  [[ ${lines[0]} == "new.sh:2: echo b $directive" ]]
  [[ ${lines[1]} == *'fix the code'* ]]
  ((${#lines[@]} == 2))
}

@test "every linter's suppression fails, on its own line or after code" {
  suppressions=(
    'x := f() //no''lint:errcheck'
    '// no''lint'
    'import os  # no''qa: F401'
    '# NO''QA'
    '# ruff: no''qa'
    '# flake8: no''qa'
    'x = f()  # type: ig''nore[attr-defined]'
    'x = f()  # ty: ig''nore[unresolved-attribute]'
    'x = f()  # pyright: ig''nore'
    '# pylint: dis''able=invalid-name'
    '# fmt: o''ff'
    '# fmt: o''n'
    'x = [1,2]  # fmt: sk''ip'
    '# isort: sk''ip_file'
    '# yapf: dis''able'
    '# shellcheck dis''able=SC2016'
    'uses: actions/checkout@v7 # zizmor: ig''nore[artipacked]'
    '// biome-ig''nore lint/style: generated'
    '-- stylua: ig''nore'
    'x := exec.Command(arg) // #no''sec G204'
    '//lint:ig''nore SA1019 old API'
    '//lint:file-ig''nore U1000 generated'
    '//revive:dis''able:unused-parameter'
    'x() // / no''lint:errcheck'
    'x() // revive:dis''able-line'
    'os.Remove(p) //gosec:dis''able G104'
    'import os  # ruff: ig''nore[F401]'
    '# ruff: file-ig''nore[F401]'
    '# ruff: dis''able[F401]'
    $'x = f()  # ty:\tig''nore'
    $'x = [1,2]  # fmt:\tsk''ip'
    'x = [1,2]  # noted; fmt: sk''ip'
    '@no_type_''check'
    '@typing.no_type_''check'
    $'# shellcheck\tdis''able=SC2086'
    '# shellcheck extended-ana''lysis=false'
  )
  printf '%s\n' "${suppressions[@]}" >all.txt
  git add all.txt
  run -1 "$check"
  ((${#lines[@]} == ${#suppressions[@]} + 1))
  for i in "${!suppressions[@]}"; do
    [[ ${lines[i]} == "all.txt:$((i + 1)): ${suppressions[i]}" ]] || return
  done
}

@test "committed and staged suppressions are both checked" {
  printf 'x = f()  # no''qa\n' >committed.py
  git add committed.py
  git commit -qm add
  printf 'x = f()  # type: ig''nore\n' >staged.py
  git add staged.py
  run -1 "$check"
  [[ $output == *'committed.py:1: '* ]]
  [[ $output == *'staged.py:1: '* ]]
}

@test "a file marked as not diffable is still checked" {
  printf '*.sh -diff\n' >.gitattributes
  printf 'echo a # shellcheck dis''able=SC2086\n' >hidden.sh
  git add .
  run -1 "$check"
  [[ ${lines[0]} == 'hidden.sh:1: '* ]]
}

@test "a disable= or extended-analysis= setting fails only in a ShellCheck rc file" {
  mkdir sub
  printf 'enable=require-double-brackets\n%s=SC2086\n' disable >.shellcheckrc
  printf '%s=SC2034\n' disable >sub/.shellcheckrc
  printf 'enable=all %s=SC2086\nextended-analysis=false\n' disable >sub/shellcheckrc
  printf '%s=1\n' disable >settings.ini
  git add .
  run -1 "$check"
  [[ ${lines[0]} == '.shellcheckrc:2: disable=SC2086' ]]
  [[ ${lines[1]} == 'sub/.shellcheckrc:1: disable=SC2034' ]]
  [[ ${lines[2]} == 'sub/shellcheckrc:1: enable=all disable=SC2086' ]]
  [[ ${lines[3]} == 'sub/shellcheckrc:2: extended-analysis=false' ]]
  ((${#lines[@]} == 5))
}

@test "other directives, lookalike words, Markdown and lock files pass" {
  printf '#!/usr/bin/env bash\n# shellcheck source=lib.sh\n. ./lib.sh\n' >tool.sh
  printf 'linters:\n  enable:\n    - nolintlint\n' >.golangci.yml
  printf 'package main\n\n//go:embed init.bash\nvar s string\n' >init.go
  printf 'fmt: online\ntype: ignored-paths\n' >config.yaml
  printf '# shellcheck %s=SC2086\n' disable >README.md
  printf 'x = 1  # %s\n' 'no''qa' >tool.lock
  printf 'city: ignore\nliberty: ignored\n' >address.yaml
  printf 'echo "fmt: off"\n' >message.sh
  git add .
  run -0 "$check"
}

@test "the check and this test pass their own check" {
  cp "$check" "$BATS_TEST_FILENAME" .
  git add .
  run -0 "$check"
}
