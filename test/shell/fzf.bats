#!/usr/bin/env bats

@test "shell pickers name the task even in a deeply nested directory" {
  export HOME="$BATS_TEST_TMPDIR/home"
  mkdir -p "$HOME/.config/gcp" "$HOME/a/long/path/to/the/current/project"
  touch "$HOME/.config/gcp/demo.env"
  cd "$HOME/a/long/path/to/the/current/project" || return

  bash -s "$BATS_TEST_DIRNAME/../../home/.config/shell" <<'SH'
source "$1/profile"
BASH_COMPLETION_VERSINFO=1
source "$1/completion.sh" 2>/dev/null

# Record the prompt and cancel before any selection can take effect.
fzf() {
  while (($#)); do
    if [[ $1 == --prompt ]]; then
      printf '[%s]\n' "$2" >>"$HOME/prompts"
      break
    fi
    shift
  done
  return 130
}
docker() { :; }
tmux() { echo main; }
READLINE_LINE=work READLINE_POINT=4
fzf_select_history
fzf_insert_paths </dev/null
fzf_select_docker_shell
docker_remove_volume
gcp_use
tmux_new
fzf_find_word work
fzf_select_markdown

choices() { COMPREPLY=(build test); }
__cli_completers[example]=choices
compopt() { :; }
COMP_KEY=90 __complete_cli example ''
SH
  diff -u - "$HOME/prompts" <<'EXPECTED'
[History > ]
[Path > ]
[Docker > ]
[Remove volume > ]
[GCP target > ]
[Session > ]
[Grep > ]
[Markdown > ]
[Complete > ]
EXPECTED
}
