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

@test "Ctrl-r offers each complete command once, newest first, and returns the selection for editing" {
  export HOME="$BATS_TEST_TMPDIR" HISTFILE=/dev/null
  # Two continuation lines look like the prefixes in Bash's unnumbered and numbered fc output.
  export MULTILINE=$'cat <<EOF\n\t indented\n1\t text\nEOF\n'
  bash -s "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" <<'SH'
source "$1"
history -c
history -s dcu
history -s g
history -s "$MULTILINE"
history -s dcu
fzf() {
  printf '[%s]\n' "$@" >"$HOME/args"
  cat >"$HOME/items"
  printf '%s\0' "$MULTILINE"
}
READLINE_LINE='cat <<'
# A Readline binding runs with history enabled but adds no entry of its own.
set -o history; fzf_select_history
[[ -o history && $READLINE_LINE == "$MULTILINE" && $READLINE_POINT == ${#MULTILINE} ]]
SH
  cmp <(printf '%s\0' dcu "$MULTILINE" g) "$HOME/items"
  diff -u - "$HOME/args" <<'EXPECTED'
[--prompt]
[History > ]
[--query]
[cat <<]
[--scheme=history]
[--read0]
[--print0]
[--bind=ctrl-r:toggle-sort,alt-r:toggle-raw]
EXPECTED
}

@test "Ctrl-r leaves the input and cursor untouched on cancellation" {
  HOME="$BATS_TEST_TMPDIR" HISTFILE=/dev/null bash -s "$BATS_TEST_DIRNAME/../../home/.config/shell/profile" <<'SH'
source "$1"
history -s 'git status'
fzf() { cat >/dev/null; return 130; }
READLINE_LINE='git st' READLINE_POINT=3
fzf_select_history
[[ $READLINE_LINE == 'git st' && $READLINE_POINT == 3 ]]
SH
}
