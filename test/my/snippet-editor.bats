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
name) printf '\0%s\0' "$data" ;;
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

@test "new expands fields inside one literal argument and preserves shell characters on replay" {
  printf '%s\n' ctrl-x:0 'text:two words' text:stg text:message >steps
  run -0 my s new printf '<%s>\n' 'hello {name}' "it's {name} in {env}" "\${env} {env}"
  [[ $output == $'<hello two words>\n<it\'s two words in stg>\n<${env} stg>' && ! -s steps ]]
  first=$output
  run -0 my s message
  [[ $output == "$first" ]]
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

@test "reuse a picker only while its dynamic parent matches the saved selection" {
  echo dev-pod >secret
  echo stg-pod >stg
  echo secret >current
  cat >steps <<'STEPS'
ctrl-d:0
text:$(cat current)
ctrl-d:1
text:$(echo fetched >>calls; cat ./{env} | fzf)
pick:0
ctrl-x:0
text:logs
STEPS
  run -0 my s new echo logs '{env}' '{pod}'
  [[ $output == 'logs secret dev-pod' && ! -s steps ]]
  [[ $(<"$book") != *secret* ]]
  run -0 my s logs
  [[ $output == 'logs secret dev-pod' && $(<calls) == fetched ]]
  echo stg >current
  run -1 my s logs
  [[ $output == *'my s edit'* && $output != *dev-pod* && $(<calls) == fetched ]]
  printf '%s\n' ctrl-s:0 pick:0 text:logs >steps
  run -0 my s edit logs
  [[ ! -s steps ]]
  run -0 my s logs
  [[ $output == 'logs stg stg-pod' ]]
}

save_static_logs() {
  echo dev-pod >dev
  echo stg-pod >stg
  cat >steps <<'STEPS'
ctrl-d:0
text:dev|stg
pick:0
ctrl-d:1
text:$(cat ./{env} | fzf)
pick:0
ctrl-s:0
text:logs
STEPS
  run -0 my s new echo logs '{env}' '{pod}'
}

@test "switching a shared parent to dynamic requires a fresh pick for each favorite" {
  save_static_logs
  printf '%s\n' ctrl-s:0 pick:0 pick:0 text:other >steps
  run -0 my s new echo logs
  echo stg >current
  cat >steps <<'STEPS'
ctrl-d:0
text:$(cat current)
ctrl-x:0
pick:0
text:logs
STEPS
  run -0 my s edit logs
  [[ $output == 'logs stg stg-pod' && ! -s steps ]]
  echo dev >current
  run -1 my s other
  [[ $output == *'my s edit'* && $output != *dev-pod* ]]
}

@test "a new dependency in a shared picker invalidates only that pick in other favorites" {
  cat >steps <<'STEPS'
ctrl-d:0
text:$(echo dev)
ctrl-d:1
text:$(echo {env}-cluster | fzf)
pick:0
ctrl-d:2
text:$(echo original | fzf)
pick:0
ctrl-s:0
text:first
STEPS
  run -0 my s new echo logs '{env}' '{cluster}' '{pod}'
  printf '%s\n' ctrl-s:0 pick:0 pick:0 text:second >steps
  run -0 my s new echo logs
  cat >steps <<'STEPS'
ctrl-d:2
text:$(echo {env}-pod | fzf)
pick:0
ctrl-s:0
text:first
STEPS
  run -0 my s edit first
  run -1 my s second
  [[ $output == *'{pod}'* && $output == *'my s edit'* ]]
  printf '%s\n' ctrl-r:0 pick:0 >steps
  run -0 my s edit second
  [[ $output == 'logs dev dev-cluster dev-pod' && ! -s steps ]]
}

@test "reextracting a changed parent with Ctrl-T clears its dependent picker" {
  save_static_logs
  printf '%s\n' ctrl-e:0 'text:echo logs stg {pod}' ctrl-t:0 pick:1 text:env ctrl-x:0 pick:0 text:logs >steps
  run -0 my s edit logs
  [[ $output == 'logs stg stg-pod' && ! -s steps ]]
  run -0 my s logs
  [[ $output == 'logs stg stg-pod' ]]
}

@test "reordering unchanged parents keeps the saved pick" {
  cat >steps <<'STEPS'
ctrl-d:2
text:$(echo {env}-{app} | fzf)
text:dev
text:api
pick:0
ctrl-s:0
text:logs
STEPS
  run -0 my s new echo logs '{env}' '{app}' '{pod}'
  printf '%s\n' ctrl-e:0 'text:echo logs {app} {env} {pod}' ctrl-r:0 >steps
  run -0 my s edit logs
  [[ $output == 'logs api dev dev-api' && ! -s steps ]]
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

@test "Readline replaces the whole word and inserts at a gap before the next argument" {
  run -0 bash -s <<'SH'
eval "$(my init bash)"
complete -W 'show stop' demo
finish() {
  printf '%s\n' :0 tab:0 >steps
  READLINE_LINE="$1$2"
  READLINE_POINT=${#1}
  my_readline snippet || exit
  printf '%s\n' "$READLINE_LINE"
}
finish 'demo sh' ' --short'
finish 'demo sh' 'ow --short'
finish 'demo ' '--short'
finish 'demo  "sh' 'ow"  --short'
finish 'demo sh' 'ow --short | cat'
SH
  [[ $output == $'demo show --short\ndemo show --short\ndemo show --short\ndemo  show  --short\ndemo show --short | cat' ]]
}

@test "Readline inserts before the first word at cursor zero" {
  printf '%s\n' name:demo tab:0 >steps
  run -0 bash -s <<'SH'
eval "$(my init bash)"
demo() { touch ran; }
READLINE_LINE='show --short'
READLINE_POINT=0
my_readline snippet || exit
printf '%s\n' "$READLINE_LINE"
SH
  [[ $output == 'demo show --short' && ! -e ran ]]
}

@test "Readline completes a word after a pipeline or redirection" {
  run -0 bash -s <<'SH'
eval "$(my init bash)"
complete -W 'show stop' demo
for line in 'demo x | demo sh' 'demo >out sh'; do
  printf '%s\n' :0 tab:0 >steps
  READLINE_LINE=$line
  READLINE_POINT=${#line}
  my_readline snippet || exit
  printf '%s\n' "$READLINE_LINE"
done
SH
  [[ $output == $'demo x | demo show\ndemo >out show' && ! -e out ]]
}

@test "successive completions stay before the untouched suffix" {
  printf '%s\n' :0 :0 tab:0 >steps
  run -0 bash -s <<'SH'
eval "$(my init bash)"
_demo() {
  case $3 in
  demo) COMPREPLY=(show) ;;
  show) COMPREPLY=(--all) ;;
  esac
}
complete -F _demo demo
READLINE_LINE='demo --short'
READLINE_POINT=5
my_readline snippet || exit
printf '%s\n' "$READLINE_LINE"
SH
  [[ $output == 'demo show --all --short' ]]
}

@test "Readline shows a branch name and quotes it once for insertion" {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  export GIT_CONFIG_GLOBAL=/dev/null GIT_CONFIG_NOSYSTEM=1
  git init -q
  git -c user.name=test -c user.email=test@example.com commit -qm first --allow-empty
  git branch 'topic/R&D'
  printf '%s\n' :0 tab:0 >steps
  run -0 bash -s <<'SH'
eval "$(my init bash)"
READLINE_LINE='my b cd topic/'
READLINE_POINT=${#READLINE_LINE}
my_readline snippet || exit
printf '%s\n' "$READLINE_LINE"
SH
  [[ $output == "my b cd 'topic/R&D'" ]]
  grep -Fx 'topic/R&D' seen
}

@test "Readline handles escaped and raw completions as literal arguments" {
  run -0 bash -s <<'SH'
eval "$(my init bash)"
_demo() { COMPREPLY=('two\ words' 'raw text' '$(touch ran)' 'raw #tag' 'C:\tmp\report'); }
complete -F _demo demo
for i in 0 1 2 3 4; do
  printf '%s\n' ":$i" tab:0 >steps
  READLINE_LINE='demo '
  READLINE_POINT=${#READLINE_LINE}
  my_readline snippet || exit
  printf '%s\n' "$READLINE_LINE"
done
SH
  diff -u - <(printf '%s\n' "$output") <<'EOF'
demo 'two words'
demo 'raw text'
demo '$(touch ran)'
demo 'raw #tag'
demo 'C:\tmp\report'
EOF
  [[ ! -e ran ]]
}
