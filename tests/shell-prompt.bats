#!/usr/bin/env bats

# Test the origin URL and the Google Cloud target in the prompt. A URL that holds a password or
# token must not show it, because the prompt ends up in screenshots, shared screens, and pasted logs.

setup() {
  # Ignore the user's Git settings, and the repository that a Git hook exports.
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE GCP_TARGET
  export HOME="$BATS_TEST_TMPDIR/home" GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  mkdir -p "$HOME/.config"
  ln -s "$(cd -- "$BATS_TEST_DIRNAME/../home/.config/shell" && pwd)" "$HOME/.config/shell"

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
  target_file foo-dev ENVIRONMENT=dev
  [[ $(GCP_TARGET=foo-dev prompt_target) == "[gcp:foo-dev dev]" ]] || return
  [[ -z $(prompt_target) ]] || return
  [[ -z $(GCP_TARGET='' prompt_target) ]]
}

@test "the prompt shows a prod target in red and another target in a different color" {
  # The red of the Tokyo Night palette that the prompt uses.
  red=$'\e[38;2;247;118;142m'
  # The environment decides the color, whatever the project ID says.
  target_file opaque-123 ENVIRONMENT=dev ENVIRONMENT=prod
  [[ $(GCP_TARGET=opaque-123 prompt_target) == "[gcp:opaque-123 prod]" ]] || return
  [[ $(GCP_TARGET=opaque-123 prompt_target_color) == "$red" ]] || return
  for environment in dev stg; do
    target_file product-api "ENVIRONMENT=$environment"
    [[ $(GCP_TARGET=product-api prompt_target) == "[gcp:product-api $environment]" ]] || return
    color=$(GCP_TARGET=product-api prompt_target_color)
    [[ -n $color && $color != "$red" ]] || return
  done
}

@test "the prompt shows a red ? when the target file does not say dev, stg or prod" {
  red=$'\e[38;2;247;118;142m'
  # Without a file, the prompt prints no error either.
  [[ $(GCP_TARGET=foo-dev prompt) != *'No such file'* ]] || return
  [[ $(GCP_TARGET=foo-dev prompt_target) == "[gcp:foo-dev ?]" ]] || return
  [[ $(GCP_TARGET=foo-dev prompt_target_color) == "$red" ]] || return
  for line in '# ENVIRONMENT=dev' ENVIRONMENT= ENVIRONMENT=demo-secret 'ENVIRONMENT="dev"'; do
    target_file foo-dev "$line"
    [[ $(GCP_TARGET=foo-dev prompt_target) == "[gcp:foo-dev ?]" ]] || return
    [[ $(GCP_TARGET=foo-dev prompt_target_color) == "$red" ]] || return
  done
}

@test "the prompt never runs a command that the target or its environment holds" {
  # shellcheck disable=SC2016
  [[ $(GCP_TARGET='$(touch pwned)' prompt_target) == '[gcp:$(touch pwned) ?]' ]] || return
  # shellcheck disable=SC2016
  target_file foo-dev 'ENVIRONMENT=$(touch pwned)'
  [[ $(GCP_TARGET=foo-dev prompt_target) == '[gcp:foo-dev ?]' ]] || return
  [[ ! -e pwned ]]
}
