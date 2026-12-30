#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  export HOME="$BATS_TEST_TMPDIR/home"
  export PATH="$HOME/bin:$BATS_TEST_DIRNAME/../../my/bin:$PATH"
  export HISTFILE="$HOME/.bash_history"
  mkdir -p "$HOME/bin"
  cd -- "$HOME" || return
  book="$HOME/.config/my/snippets.json"
  cat >bin/fzf <<'SH'
#!/usr/bin/env bash
if [[ " $* " == *" --read0 "* ]]; then mapfile -d '' -t rows; else mapfile -t rows; fi
printf '%s\n' "$@" "${rows[@]}" >>seen
IFS= read -r step <steps || exit 130
sed '1d' steps >left && mv left steps
key=${step%%:*}
data=${step#*:}
case "$key" in
text) printf '%s\0\0 \0' "$data" ;;
ref) printf '%s\0ctrl-v\0 \0' "$data" ;;
pick) for i in $data; do printf '%s\0' "${rows[i]}"; done ;;
field) printf '%s\n' "${rows[data]}" ;;
*) printf '%s\0%s\0' "$key" "${rows[data]}" ;;
esac
SH
  chmod +x bin/fzf
}

@test "save from history without execution and run by name without fzf" {
  echo 'printf %s hello >result' >"$HISTFILE"
  printf '%s\n' ctrl-s:1 text:greet >steps
  run -0 my s
  [[ ! -e result && ! -s steps ]]
  run -0 my s greet
  [[ $(<result) == hello ]]
  printf '%s\n' :0 >steps
  echo old >result
  run -0 my s
  [[ $(<result) == hello ]]
}

@test "extract individual substitutions from history and edit one once" {
  echo 'echo build-trigger api --substitutions=_ENV=dev,_TAG=v1' >"$HISTFILE"
  printf '%s\n' :1 ctrl-t:0 'pick:2 3' text:tag text:env ctrl-s:0 text:deploy >steps
  run -0 my s
  [[ ! -s steps && -z $output ]]
  jq -e '.favorites.deploy.line == "echo build-trigger api --substitutions=_ENV={env},_TAG={tag}"' "$book"
  printf '%s\n' ctrl-e:0 :1 pick:1 text:v2 ctrl-r:0 >steps
  run -0 my s
  [[ $output == 'build-trigger api --substitutions=_ENV=dev,_TAG=v2' && ! -s steps ]]
  run -0 my s deploy
  [[ $output == 'build-trigger api --substitutions=_ENV=dev,_TAG=v1' ]]
  jq -e '.commands["echo build-trigger api"].recent.tag == ["v1","v2"]' "$book"
}

@test "build shared field sources and reset only the dependent picker when the parent changes" {
  echo 'dev-pod' >dev
  echo 'stg-pod' >stg
  cat >steps <<'STEPS'
ctrl-d:0
text:dev|stg
pick:0
ctrl-d:1
ref:$(cat ./
field:0
text:$(cat ./{env} | fzf)
pick:0
ctrl-d:2
text:short|long
pick:1
ctrl-x:0
text:logs
STEPS
  run -0 my s new echo logs '{env}' '{pod}' '{tail}'
  [[ $output == 'logs dev dev-pod long' && ! -s steps ]]
  # shellcheck disable=SC2016
  grep -Fx -- '--query=$(cat ./{env}' seen
  printf '%s\n' :0 pick:1 ctrl-r:0 pick:0 >steps
  run -0 my s edit logs
  [[ $output == 'logs stg stg-pod long' && ! -s steps ]]
  run -0 my s logs
  [[ $output == 'logs dev dev-pod long' ]]
  printf '%s\n' ctrl-s:0 pick:1 pick:0 pick:1 text:other >steps
  run -0 my s new echo logs
  run -0 my s other
  [[ $output == 'logs stg stg-pod short' ]]
}

@test "invalid source can be corrected and a dynamic source stays idle until execution" {
  cat >steps <<'STEPS'
ctrl-d:0
text:$(bad
text:$(touch fetched; echo value)
ctrl-s:0
text:show
STEPS
  run -0 my s new echo '{test}'
  [[ ! -e fetched && ! -s steps ]]
  run -0 my s show
  [[ $output == value && -e fetched ]]
}

@test "Readline returns the edited command for inspection without running it" {
  printf '%s\n' ctrl-e:0 'text:touch {file}' tab:0 'text:file one' >steps
  run -0 bash -s <<'SH'
eval "$(my init bash)"
READLINE_LINE='touch file'
READLINE_POINT=6
my_readline snippet || exit
printf '%s\n%s\n' "$READLINE_LINE" "$READLINE_POINT"
SH
  [[ ${lines[0]} == "touch 'file one'" && ${lines[1]} == 16 && ! -e 'file one' ]]
}

@test "Readline completes a partial word before a suffix without swallowing other arguments" {
  printf '%s\n' :0 tab:0 >steps
  run -0 bash -s <<'SH'
eval "$(my init bash)"
complete -W 'show stop' demo
READLINE_LINE='demo sh --short'
READLINE_POINT=7
my_readline snippet || exit
printf '%s\n' "$READLINE_LINE"
SH
  [[ $output == 'demo show --short' ]]
}
