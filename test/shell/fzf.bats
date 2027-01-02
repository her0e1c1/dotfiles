#!/usr/bin/env bats

load gcp

load profile

@test "shell pickers name the task even in a deeply nested directory" {
  export HOME="$BATS_TEST_TMPDIR/home"
  setup_my_profile
  mkdir -p "$HOME/.config/gcp" "$HOME/dotfiles/gcp" "$HOME/a/long/path/to/the/current/project"
  touch "$HOME/.config/gcp/demo.env"
  copy_cli "$HOME/dotfiles/gcp"
  cd "$HOME/a/long/path/to/the/current/project" || return
  cat >"$HOME/.local/bin/fzf" <<'SH'
#!/bin/bash
while (($#)); do
  if [[ $1 == --prompt ]]; then
    printf '[%s]\n' "$2" >>"$HOME/prompts"
    break
  fi
  shift
done
exit 130
SH
  chmod +x "$HOME/.local/bin/fzf"

  bash -s "$HOME/.config/shell" <<'SH'
source "$1/profile"
BASH_COMPLETION_VERSINFO=1
source "$1/completion.sh" 2>/dev/null

docker() { :; }
export READLINE_LINE=work READLINE_POINT=4
my open list --insert </dev/null
gcp use

choices() { COMPREPLY=(build test); }
__cli_completers[example]=choices
compopt() { :; }
COMP_KEY=90 __complete_cli example ''
SH
  diff -u - "$HOME/prompts" <<'EXPECTED'
[Path > ]
[GCP target > ]
[Complete > ]
EXPECTED
}
