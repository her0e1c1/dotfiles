#!/usr/bin/env bats

# Test the origin URL and the Google Cloud target in the prompt. A URL that holds a password or
# token must not show it, because the prompt ends up in screenshots, shared screens, and pasted logs.

setup() {
  # Ignore the user's Git settings, and the repository that a Git hook exports.
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE GCP_TARGET
  export HOME="$BATS_TEST_TMPDIR/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  mkdir -p "$HOME/.config"
  ln -s "$(cd -- "$BATS_TEST_DIRNAME/../../home/.config/shell" && pwd)" "$HOME/.config/shell"

  git init -q -b master "$BATS_TEST_TMPDIR/repo"
  cd -- "$BATS_TEST_TMPDIR/repo" || return
  git remote add origin unset
}

# Prints what an interactive shell prints, the prompt included, with its color escapes. /bin/bash
# is Bash 3.2 on macOS, while bats runs in the first bash on PATH.
prompt() {
  /bin/bash --rcfile "$HOME/.config/shell/profile" -i </dev/null 2>&1 | sed $'s/\r$//'
}

# Prints the URL that the prompt shows when origin is $1.
prompt_url() {
  git remote set-url origin "$1"
  prompt | sed $'s/\e\\[[0-9;]*m//g' | sed -n 's/.* \[master:\(.*\)]$/\1/p'
}

# Prints the target segment that ends the first line of the prompt.
prompt_target() {
  prompt | sed $'s/\e\\[[0-9;]*m//g' | sed -n 's/.* \(\[gcp:.*]\)$/\1/p'
}

# Prints the color escape in front of the target segment.
prompt_target_color() {
  prompt | sed -n $'s/.*\\(\e\\[[0-9;]*m\\)\\[gcp:.*/\\1/p'
}

# Writes the lines $2... to the file of the target $1.
target_file() {
  mkdir -p "$HOME/.config/gcp"
  printf '%s\n' "${@:2}" >"$HOME/.config/gcp/$1.env"
}

# Reads lines of "<origin> <URL that the prompt must show>".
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

@test "the prompt shows the Google Cloud target only when one is selected" {
  target_file dev GOOGLE_CLOUD_PROJECT=demo-project
  [[ $(GCP_TARGET=dev prompt_target) == "[gcp:dev demo-project]" ]] || return
  [[ -z $(prompt_target) ]] || return
  [[ -z $(GCP_TARGET='' prompt_target) ]]
}

@test "the prompt shows the last project of the target file, without quotes or a comment" {
  target_file dev '# GOOGLE_CLOUD_PROJECT=no-project' GOOGLE_CLOUD_PROJECT=old-project 'GOOGLE_CLOUD_PROJECT="demo-project" # shared'
  [[ $(GCP_TARGET=dev prompt_target) == "[gcp:dev demo-project]" ]]
}

@test "the prompt shows only the name without a project" {
  # Without a file, the prompt prints no error either.
  [[ $(GCP_TARGET=foo-dev prompt) != *'No such file'* ]] || return
  [[ $(GCP_TARGET=foo-dev prompt_target) == "[gcp:foo-dev]" ]] || return
  for line in '# GOOGLE_CLOUD_PROJECT=demo-project' GOOGLE_CLOUD_PROJECT=; do
    target_file foo-dev ENVIRONMENT=dev "$line"
    [[ $(GCP_TARGET=foo-dev prompt_target) == "[gcp:foo-dev]" ]] || return
  done
}

@test "the environment of the target decides its color in the prompt, whatever the names say" {
  # Colors of the Tokyo Night palette: green, cyan, and red.
  while read -r environment color; do
    target_file product-api GOOGLE_CLOUD_PROJECT=demo-prod ENVIRONMENT=other "ENVIRONMENT=$environment"
    [[ $(GCP_TARGET=product-api prompt_target) == "[gcp:product-api demo-prod]" ]] || return
    [[ $(GCP_TARGET=product-api prompt_target_color) == $'\e['"38;2;${color}m" ]] || return
  done <<'COLORS'
dev 158;206;106
stg 125;207;255
staging 125;207;255
pro 247;118;142
prd 247;118;142
prod 247;118;142
production 247;118;142
COLORS
}

@test "the prompt is yellow without a known environment and never shows the unknown one" {
  yellow=$'\e[38;2;224;175;104m'
  for line in '# ENVIRONMENT=prod' ENVIRONMENT= ENVIRONMENT=demo-secret 'ENVIRONMENT="prod"'; do
    target_file foo-prod GOOGLE_CLOUD_PROJECT=demo-prod "$line"
    [[ $(GCP_TARGET=foo-prod prompt_target) == "[gcp:foo-prod demo-prod]" ]] || return
    [[ $(GCP_TARGET=foo-prod prompt_target_color) == "$yellow" ]] || return
  done
}

@test "the prompt never runs a command that the target or its file holds" {
  # shellcheck disable=SC2016
  [[ $(GCP_TARGET='$(touch pwned)' prompt_target) == '[gcp:$(touch pwned)]' ]] || return
  # shellcheck disable=SC2016
  target_file foo-dev 'GOOGLE_CLOUD_PROJECT=$(touch${IFS}pwned)' 'ENVIRONMENT=$(touch pwned)'
  # shellcheck disable=SC2016
  [[ $(GCP_TARGET=foo-dev prompt_target) == '[gcp:foo-dev $(touch${IFS}pwned)]' ]] || return
  [[ ! -e pwned ]]
}
