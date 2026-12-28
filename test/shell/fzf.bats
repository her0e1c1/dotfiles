#!/usr/bin/env bats

@test "shell pickers name the task even in a deeply nested directory" {
  export MISE_DATA_DIR="${MISE_DATA_DIR:-$HOME/.local/share/mise}"
  export HOME="$BATS_TEST_TMPDIR/home" MISE_TRUSTED_CONFIG_PATHS="$BATS_TEST_TMPDIR"
  mkdir -p "$HOME/.config/gcp" "$HOME/.local/bin" "$HOME/dotfiles/gcp" "$HOME/a/long/path/to/the/current/project"
  touch "$HOME/.config/gcp/demo.env"
  cp -- "$BATS_TEST_DIRNAME"/../../gcp/{mise.toml,target.sh,targets.sh,target-value.sh} "$HOME/dotfiles/gcp/"
  cp -- "$BATS_TEST_DIRNAME/../../home/.local/bin/gcp" "$HOME/.local/bin/"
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

  bash -s "$BATS_TEST_DIRNAME/../../home/.config/shell" <<'SH'
source "$1/profile"
BASH_COMPLETION_VERSINFO=1
source "$1/completion.sh" 2>/dev/null

docker() { :; }
tmux() { echo main; }
READLINE_LINE=work READLINE_POINT=4
__my_insert_paths </dev/null
docker_remove_volume
gcp use
tmux_new

choices() { COMPREPLY=(build test); }
__cli_completers[example]=choices
compopt() { :; }
COMP_KEY=90 __complete_cli example ''
SH
  diff -u - "$HOME/prompts" <<'EXPECTED'
[Path > ]
[Remove volume > ]
[GCP target > ]
[Session > ]
[Complete > ]
EXPECTED
}
