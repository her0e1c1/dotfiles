#!/usr/bin/env bats

setup() {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE GCP_TARGET
  export HOME="$BATS_TEST_TMPDIR/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  mkdir -p "$HOME/.config"
  ln -s "$(cd -- "$BATS_TEST_DIRNAME/../../home/.config/shell" && pwd)" "$HOME/.config/shell"

  git init -q -b master "$BATS_TEST_TMPDIR/repo"
  cd -- "$BATS_TEST_TMPDIR/repo" || return
  git remote add origin unset
}

prompt() {
  /bin/bash --rcfile "$HOME/.config/shell/profile" -i </dev/null 2>&1 | sed $'s/\r$//'
}

prompt_url() {
  git remote set-url origin "$1"
  prompt | sed $'s/\e\\[[0-9;]*m//g' | sed -n 's/.* \[master:\(.*\)]$/\1/p'
}

prompt_target() {
  prompt | sed $'s/\e\\[[0-9;]*m//g' | sed -n 's/.* \(\[gcp:.*]\)$/\1/p'
}

target_file() {
  mkdir -p "$HOME/.config/gcp"
  printf '%s\n' "${@:2}" >"$HOME/.config/gcp/$1.env"
}

expect_prompt_urls() {
  local origin want
  while read -r origin want; do
    diff -u -L "$origin: expected" -L "$origin: actual" <(echo "$want") <(prompt_url "$origin")
  done
}

@test "the prompt hides credentials in the origin URL" {
  expect_prompt_urls <<'URLS'
https://user:token@host.invalid/o/r.git https://host.invalid/o/r.git
https://token@host.invalid/o/r.git https://host.invalid/o/r.git
https://user:to/ken@host.invalid/o/r.git https://host.invalid/o/r.git
https://user:to@ken@host.invalid/o/r.git https://host.invalid/o/r.git
https://user:to://ken@host.invalid:8443/o/r.git https://host.invalid:8443/o/r.git
ssh://user:token@host.invalid/o/r.git ssh://host.invalid/o/r.git
URLS
}

@test "the prompt shows an origin URL without credentials as it is" {
  expect_prompt_urls <<'URLS'
https://host.invalid/o/r.git https://host.invalid/o/r.git
https://host.invalid:8443/o/r.git https://host.invalid:8443/o/r.git
git@host.invalid:o/r.git git@host.invalid:o/r.git
/srv/git/r.git /srv/git/r.git
URLS
}

@test "the next prompt keeps Git and drops inactive mise and GCP details" {
  target_file dev GOOGLE_CLOUD_PROJECT=demo-project
  mkdir -p "$HOME/.local/bin" project
  touch project/mise.toml
  cat >"$HOME/.local/bin/mise" <<'SH'
#!/bin/sh
if [ "$1" = config ] && [ -f mise.toml ]; then echo mise.toml; fi
SH
  chmod +x "$HOME/.local/bin/mise"
  cd project || return
  GCP_TARGET=dev /bin/bash --rcfile "$HOME/.config/shell/profile" -i 2>prompts <<'INPUT'
unset GCP_TARGET; builtin cd ..
INPUT
  sed $'s/\r$//;s/\e\\[[0-9;]*m//g' prompts | sed -n 's/.* \(\[master:.*\)$/\1/p' >actual
  diff -u - actual <<'EXPECTED'
[master:unset] [mise.toml] [gcp:dev demo-project]
[master:unset]
EXPECTED
}

@test "the prompt shows the Google Cloud target in yellow only when one is selected" {
  target_file dev GOOGLE_CLOUD_PROJECT=demo-project
  [[ $(GCP_TARGET=dev prompt) == *$'\e[38;2;224;175;104m[gcp:dev demo-project]'* ]] || return
  [[ -z $(prompt_target) ]] || return
  [[ -z $(GCP_TARGET='' prompt_target) ]]
}

@test "the prompt shows the last project of the target file, without quotes or a comment" {
  target_file dev '# GOOGLE_CLOUD_PROJECT=no-project' GOOGLE_CLOUD_PROJECT=old-project 'GOOGLE_CLOUD_PROJECT="demo-project" # shared'
  [[ $(GCP_TARGET=dev prompt_target) == "[gcp:dev demo-project]" ]]
}

@test "the prompt shows only the name without a project" {
  [[ $(GCP_TARGET=foo-dev prompt) != *'No such file'* ]] || return
  [[ $(GCP_TARGET=foo-dev prompt_target) == "[gcp:foo-dev]" ]] || return
  for line in '# GOOGLE_CLOUD_PROJECT=demo-project' GOOGLE_CLOUD_PROJECT=; do
    target_file foo-dev "$line"
    [[ $(GCP_TARGET=foo-dev prompt_target) == "[gcp:foo-dev]" ]] || return
  done
}

@test "the prompt never runs a command that the target or its file holds" {
  # shellcheck disable=SC2016
  [[ $(GCP_TARGET='$(touch pwned)' prompt_target) == '[gcp:$(touch pwned)]' ]] || return
  # shellcheck disable=SC2016
  target_file foo-dev 'GOOGLE_CLOUD_PROJECT=$(touch${IFS}pwned)'
  # shellcheck disable=SC2016
  [[ $(GCP_TARGET=foo-dev prompt_target) == '[gcp:foo-dev $(touch${IFS}pwned)]' ]] || return
  [[ ! -e pwned ]]
}

@test "reloading the profile keeps one prompt hook and the existing command" {
  PROMPT_COMMAND=': existing' bash --rcfile "$HOME/.config/shell/profile" -i <<'INPUT'
{
  source ~/.config/shell/profile
  source ~/.config/shell/profile
  printf '%s\n' "$PROMPT_COMMAND" | tr ';' '\n' >pending
}
printf '%s\n' "$PROMPT_COMMAND" | tr ';' '\n' >hooks
INPUT
  [[ $(grep -Fxc __profile_check pending) == 1 ]] || return
  grep -E '^(bash_post_command_hook|: existing|__profile_check)$' hooks |
    diff -u <(printf '%s\n' bash_post_command_hook ': existing') -
}

@test "reloading the profile keeps internal directory changes independent of the cd alias" {
  bash --rcfile "$HOME/.config/shell/profile" -i <<'INPUT'
declare -f git_submodule_reset serve_html >before
alias cd=false
source ~/.config/shell/profile
declare -f git_submodule_reset serve_html >after
INPUT
  diff -u before after
}
