#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
}

@test "rm advertises multi-selection in the command list and its own help" {
  run -0 "$my" --help
  grep -Eq '^  rm +.*Tab to select multiple' <<<"$output"
  local group
  for group in tmux docker traefik worktree hc hd hf; do
    run -0 "$my" "$group" --help
    grep -Eq '^  rm +.*Tab to select multiple' <<<"$output"
    run -0 "$my" "$group" rm --help
    [[ $output == *"Tab to select multiple"* ]]
  done
  run -0 "$my" tmux go --help
  [[ $output != *"Tab to select multiple"* ]]
}

@test "path and url advertise multi-selection in the command list and their own help" {
  run -0 "$my" --help
  local command root=$output
  for command in path url; do
    grep -Eq "^  $command +.*Tab to select multiple" <<<"$root"
    run -0 "$my" help "$command"
    [[ $output == *"Tab to select multiple"* ]]
  done
}
