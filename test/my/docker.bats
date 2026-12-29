#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  unset DOCKER_HOST DOCKER_CONTEXT
  cd -- "$BATS_TEST_TMPDIR" || return
  export PATH="$PWD:$PATH" fixture="$PWD" project_dir="$PWD/Lee's project"
  mkdir "$project_dir"
  printf -v web_id '%064x' 17
  printf -v other_id '%064x' 23
  export web_id other_id
  cat >docker <<'SH'
#!/bin/bash
case "$*" in
"ps --quiet --no-trunc --all")
  [[ -n $empty ]] || printf '%s\n' "$web_id" "$other_id" stopped crash
  exit "${list_status:-0}" ;;
"ps --quiet --no-trunc --filter status=running")
  [[ -n $empty ]] || printf '%s\n' "$web_id" "$other_id"
  exit "${list_status:-0}" ;;
"container inspect --format "*" $web_id $other_id"*)
  [[ -z $inspect_status ]] || exit "$inspect_status"
  cat <<EOF
{"id":"$web_id","name":"/work-web-1","project":"acme","service":"api","directory":"$project_dir","state":"running","health":"healthy","image":"shop/api:latest","started":"2025-02-03T14:00:00Z","mounts":[{"Type":"bind","Source":"/src","Destination":"/app","RW":false}],"ports":{"8080/tcp":[{"HostIp":"0.0.0.0","HostPort":"3000"}]$extra_ports}}
{"id":"$other_id","name":"/lab-web","project":"","service":"","directory":"","state":"running","ports":{}}
EOF
  if [[ $* == *" stopped crash" ]]; then
    printf '{"id":"stopped","name":"/worker","state":"exited","exitCode":23,"directory":"%s"}\n' "$worker_dir"
    echo '{"id":"crash","name":"/broken","state":"restarting","exitCode":1}'
  fi
  exit 0 ;;
"context inspect --format "*)
  [[ -z $slow ]] || sleep 10 3>&-
  if [[ -n $changed && -e "$fixture/change" ]]; then
    echo "dev ssh://other"
  else
    echo "dev ${endpoint:-unix:///var/run/docker.sock}"
  fi
  [[ -z $changed ]] || touch "$fixture/change"
  touch "$fixture/inspected" ;;
"exec "*|"logs "*|"restart "*|"stop "*|"rm "*)
  printf '%s\n' "$DOCKER_CLI_HINTS" >"$fixture/hints"
  printf '[%s]\n' "$@" | tee "$fixture/invoked"
  exit "${action_status:-0}" ;;
*) echo "unexpected docker $*" >&2; exit 99 ;;
esac
SH
  cat >fzf <<'SH'
#!/bin/bash
rows=$(cat)
case "$rows" in
"$web_id"*|"$other_id"*|stopped*|crash*) step=container; match=${target:-$web_id} ;;
[0-9]*) step=port; match=4000 ;;
*) step=action; match=${action:-logs} ;;
esac
printf '%s\n' "$rows" >"$step.rows"
printf '%s\n' "$@" >"$step.args"
[[ $cancel != "$step" ]] || exit "${picker_status:-130}"
if [[ $step == container ]]; then
  printf '%s\n' "$key"
  [[ -z $forged ]] || { echo forged; exit 0; }
  [[ -z $multiple ]] || { printf '%s\n' "$rows"; exit 0; }
fi
grep "^$match" <<<"$rows" || exit 99
if [[ -n $second_id ]]; then
  grep "^$second_id" <<<"$rows" || echo "$second_id"
fi
SH
  printf '#!/bin/bash\necho "wslview $*"\n' >wslview
  cat >lsof <<'SH'
#!/bin/bash
[[ -n $listener ]] || exit 1
case "$*" in
*-Fn0) printf 'n%s\0' "$listener" ;;
*) echo 123 ;;
esac
SH
  cat >pbcopy <<'SH'
#!/bin/bash
cat >"$fixture/clipboard"
SH
  chmod +x docker fzf wslview lsof pbcopy
}

@test "my pt matches a published host port even without a visible host listener" {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  git init -q -b feat/login "$project_dir"
  export extra_ports=',"9090/tcp":[{"HostIp":"127.0.0.1","HostPort":"4000"}]'
  run -0 "$my" pt 3000
  [[ $output == $'[logs]\n[--tail]\n[100]\n[--follow]\n['"$web_id"']' ]]
  grep -F 'acme/api' action.rows
  grep -F '3000→8080' action.rows
  grep -F "$project_dir" action.rows
  grep -F 'feat/login' action.rows
  run ! grep -F '4000' action.rows
  [[ $(awk '{print $1}' action.rows | sort | xargs) == 'cd copy logs open shell' ]]
  action="cd" run -0 "$my" pt 3000
  [[ $output == "$project_dir" ]]
  action=shell action_status=7 run -7 "$my" pt 3000
  [[ $output == *"[$web_id]"$'\n[sh]' ]]
  action=open run -0 "$my" pt 4000
  [[ $output == "wslview http://localhost:4000" && ! -e port.rows ]]
}

@test "my pt shows Docker and host details together and stays usable with Docker offline" {
  export listener="$PWD" action=open
  run -0 "$my" pt 3000
  grep -F 'PID 123' action.rows
  grep -F 'acme/api' action.rows
  endpoint=ssh://host run -0 "$my" pt 3000
  run ! grep -F 'acme/api' action.rows
  list_status=1 run -0 "$my" pt 3000
  [[ $output == "wslview http://localhost:3000" ]]
  run ! grep -F 'logs' action.rows
}

@test "my pt gives up on Docker in time when a docker wrapper leaves a child process running" {
  export listener="$PWD" action=open
  SECONDS=0
  slow=1 run -0 "$my" pt 3000
  ((SECONDS < 6))
  [[ $output == "wslview http://localhost:3000" ]]
}

@test "my pt ignores remote, non-loopback-only, internal and UDP ports" {
  export extra_ports=',"9090/tcp":[{"HostIp":"192.0.2.1","HostPort":"4000"}],"53/udp":[{"HostIp":"0.0.0.0","HostPort":"5300"}]'
  endpoint=ssh://host run -1 "$my" pt 3000
  for port in 300 8080 4000 5300; do
    run -1 "$my" pt "$port"
  done
  [[ ! -e action.rows ]]
}

@test "my docker shows Compose services and standalone containers with a hidden log preview" {
  run -0 "$my" docker
  grep -F "$web_id"$'\t' container.rows | grep -F 'acme/api' | grep -F 3000 | grep -F work-web-1
  grep -F "$other_id"$'\t' container.rows | grep -F lab-web
  grep -F -- '--with-nth=2..' container.args
  grep -F 'hidden' container.args
  grep -Fx 'ctrl-v:toggle-preview' container.args
  grep -F 'Ctrl-V: logs' container.args
  grep -F 'docker logs --tail 30 {1} 2>&1' container.args
  [[ $(awk '{print $1}' action.rows | sort | xargs) == 'cd copy info logs open restart shell stop' ]]
  [[ $output == $'[logs]\n[--tail]\n[100]\n[--follow]\n['"$web_id"']' ]]
  run ! grep -Fi 'ctrl-p:' container.args
  run ! grep -F 'Tab: select multiple' container.args
}

@test "shell picks by container ID, keeps the detach keys and returns the exec status" {
  target="$other_id" action_status=7 run -7 "$my" docker shell
  [[ -f container.rows && ! -e action.rows ]]
  [[ $output == $'[exec]\n[--detach-keys]\n[ctrl-q,q]\n[-it]\n['"$other_id"$']\n[sh]' ]]
}

@test "unique queries skip the container picker and ambiguous queries keep it" {
  action_status=9 run -9 "$my" docker logs AcM
  [[ $output == *"[$web_id]" && ! -e container.rows ]]
  run -0 "$my" docker LAB
  [[ ! -e container.rows && $output == *"[$other_id]" ]]
  [[ $(awk '{print $1}' action.rows | sort | xargs) == 'info logs restart shell stop' ]]
  run -0 "$my" docker logs web
  [[ -f container.rows && $output == *"[$web_id]" ]]
}

@test "cd prints the project directory or changes the calling Bash directory" {
  run -0 "$my" docker cd API
  [[ $output == "$project_dir" ]]
  eval "$("$my" init bash)"
  my docker cd api
  [[ $PWD == "$project_dir" ]]
}

@test "open uses the exact published TCP port or asks which mapping to open" {
  export extra_ports=',"9090/tcp":[{"HostIp":"127.0.0.1","HostPort":"4000"}],"53/udp":[{"HostIp":"0.0.0.0","HostPort":"5300"}]'
  run -0 "$my" docker open 3000
  [[ $output == 'wslview http://localhost:3000' && ! -e port.rows ]]
  action=open run -0 "$my" docker 4000
  [[ $output == 'wslview http://localhost:4000' && ! -e port.rows && ! -e container.rows ]]
  run -0 "$my" docker open api
  [[ $output == 'wslview http://localhost:4000' && $(wc -l <port.rows) -eq 2 ]]
  grep -F '4000→9090' port.rows
  for port in 300 8080 5300; do
    run -1 "$my" docker logs "$port"
    [[ $output != *'[logs]'* ]]
  done
}

@test "docker open accepts loopback TCP endpoints and rejects remote or malformed endpoints" {
  for host in localhost 127.0.0.1 '[::1]'; do
    endpoint="tcp://$host:2375" run -0 "$my" docker open 3000
    [[ $output == 'wslview http://localhost:3000' ]]
  done
  for address in tcp://192.0.2.1:2375 ssh://localhost 'tcp://[::1'; do
    endpoint="$address" run -1 "$my" docker open 3000
    [[ $output == 'my docker: a local Docker connection is required' ]]
  done
}

@test "unavailable actions fail and remote ports never open on localhost" {
  run -1 "$my" docker cd lab
  [[ $output == *"local Compose project directory"* ]]
  run -1 "$my" docker open lab
  [[ $output == *"published TCP port"* ]]
  project_dir="$PWD/missing" run -1 "$my" docker cd acme
  endpoint=ssh://host run -1 "$my" docker open acme
  [[ $output != *wslview* ]]
  endpoint=ssh://host run -0 "$my" docker acme
  [[ $(awk '{print $1}' action.rows | sort | xargs) == 'info logs restart shell stop' ]]
}

@test "without a query cd asks even when just one project directory is available" {
  run -0 "$my" docker cd
  [[ $output == "$project_dir" && $(wc -l <container.rows) -eq 1 && ! -e action.rows ]]
  grep -F "$web_id" container.rows
}

@test "cancelling any picker exits successfully without performing the action" {
  export extra_ports=',"9090/tcp":[{"HostIp":"127.0.0.1","HostPort":"4000"}]'
  for step in container action port; do
    cancel="$step" action=open run -0 "$my" docker
    [[ -e $step.rows && -z $output ]]
  done
  cancel=container picker_status=1 run -0 "$my" docker shell
  [[ -z $output ]]
}

@test "empty lists, no matches and Docker errors never launch a picker" {
  empty=1 run -0 "$my" docker
  empty=1 run -1 "$my" docker shell api
  run -1 "$my" docker logs missing
  list_status=5 run -5 "$my" docker shell
  inspect_status=6 run -6 "$my" docker
  [[ ! -e container.rows && ! -e action.rows ]]
}

@test "list and the picker put the current Compose project first and show health and branch" {
  unset GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  git init -q -b feat/login "$project_dir"
  mkdir "$project_dir/src"
  cd "$project_dir/src" || return
  run -0 "$my" d list
  [[ ${lines[0]} == *"STATUS"*"BRANCH"* ]]
  [[ ${lines[1]} == "* acme/api"*"3000→8080"*"healthy"*"feat/login"*"work-web-1" ]]
  [[ ${lines[2]} == *"running"*"lab-web" && ! -f container.rows ]]
  run -0 "$my" d shell
  [[ $(head -1 container.rows) == "$web_id"*'* acme/api'*'feat/login'* ]]
  run -0 "$my" docker list --here
  [[ $output == *'work-web-1'* && $output != *'lab-web'* ]]
  run -0 "$my" d --here shell web
  [[ $output == *"[$web_id]"* ]]
  run -1 "$my" d logs --here lab
  [[ $output == *"current Compose project"* ]]
  endpoint=ssh://other run -1 "$my" d list --here
  endpoint=ssh://other run -0 "$my" d list
  [[ $output != *feat/login* && $output != *"* acme/api"* ]]
}

@test "Ctrl-Y copies only the container name and forged picker results cannot run actions" {
  key=ctrl-y run -0 "$my" d
  cmp <(printf work-web-1) clipboard
  grep -Fx -- '--expect' container.args
  grep -Fx 'ctrl-y' container.args
  [[ ! -e invoked && ! -e action.rows ]]
  key=ctrl-x run -1 "$my" d shell
  forged=1 run -1 "$my" d shell
  multiple=1 run -1 "$my" d shell
  [[ ! -e invoked ]]
}

@test "info shows the image, uptime, service, ports and mounts without needing a picker" {
  run -0 "$my" d info acme
  [[ $output == *work-web-1*acme/api*shop/api:latest*healthy*Uptime*3000→8080* ]]
  [[ $output == *'Mount'*'bind "/src" → "/app" (ro)'* && ! -e container.rows ]]
  run -0 "$my" d info --all worker
  [[ $output == *"exited (23)"* ]]
}

@test "logs --all includes stopped and restarting containers and --since removes the default tail" {
  run -1 "$my" d logs worker
  run -0 "$my" d list --all
  [[ $output == *'restarting (1)'*'exited (23)'* ]]
  run -0 "$my" d logs --all worker
  [[ $output == $'[logs]\n[--tail]\n[100]\n[stopped]' ]]
  run -0 "$my" d logs --all --since 5m broken
  [[ $output == $'[logs]\n[--since]\n[5m]\n[crash]' ]]
  run -0 "$my" d logs api --since 5m
  [[ $output == $'[logs]\n[--since]\n[5m]\n[--follow]\n['"$web_id"']' ]]
  run -2 "$my" d shell --all worker
}

@test "copy shares port selection with open and never copies an unreachable URL" {
  export extra_ports=',"9090/tcp":[{"HostIp":"127.0.0.1","HostPort":"4000"}],"92/tcp":[{"HostIp":"192.0.2.1","HostPort":"8092"}]'
  run -0 "$my" d copy 3000
  cmp <(printf http://localhost:3000) clipboard
  [[ ! -e port.rows ]]
  action=copy run -0 "$my" d api
  [[ $(wc -l <port.rows) -eq 2 ]]
  run -1 "$my" d copy 8092
  endpoint=ssh://host run -1 "$my" d copy api
  cmp <(printf http://localhost:4000) clipboard
}

@test "exec requires --, preserves argument boundaries and returns the child status" {
  run -2 "$my" d exec api
  run -2 "$my" d exec api --
  run -2 "$my" d exec api lab -- pwd
  [[ ! -e invoked && ! -e inspected ]]
  action_status=17 run -17 "$my" d exec api -- bin/rails c --flag 'a b' '' '; echo never'
  [[ $output == $'[exec]\n[-i]\n['"$web_id"$']\n[bin/rails]\n[c]\n[--flag]\n[a b]\n[]\n[; echo never]' ]]
  target=$other_id run -0 "$my" d exec -- pwd
  [[ $output == *"[$other_id]"$'\n[pwd]' && -e container.rows ]]
}

@test "my docker exec disables Docker CLI hints without changing other actions" {
  export DOCKER_CLI_HINTS=true
  run -0 "$my" docker exec -- ls
  grep -Fx false hints
  run -0 "$my" docker logs api
  grep -Fx true hints
}

@test "stop and restart show the target and confirm a single container ID before acting" {
  run -0 "$my" d stop api </dev/null
  [[ $output == *dev*work-web-1*"$web_id"*"y/N"* && ! -e invoked ]]
  changed=1 run -1 "$my" d restart api <<<y
  [[ ! -e invoked ]]
  action=restart run -0 "$my" d api <<<y
  cmp <(printf '[restart]\n[%s]\n' "$web_id") invoked
  action_status=8 run -8 "$my" d stop lab <<<y
  cmp <(printf '[stop]\n[%s]\n' "$other_id") invoked
}

@test "rm always asks for selection and confirmation before removing only the chosen containers" {
  target=stopped run -0 "$my" d rm worker <<<n
  [[ $output == *'worker'*'exited (23)'*'discard'* && ! -e invoked ]]
  grep -Fx -- '--multi' container.args
  grep -F 'Tab: select multiple' container.args
  cancel=container run -0 "$my" d rm <<<y
  forged=1 run -1 "$my" d rm <<<y
  [[ ! -e invoked ]]
  multiple=1 run -0 "$my" d rm web <<<y
  cmp <(printf '[rm]\n[--force]\n[%s]\n[%s]\n' "$other_id" "$web_id") invoked
}

@test "rm copies names and removes containers in selection order even when it reverses the list" {
  export second_id="$other_id"
  key=ctrl-y run -0 "$my" d rm web <<<y
  [[ $(head -1 container.rows) == "$other_id"* && ! -e invoked ]]
  cmp <(printf 'work-web-1\nlab-web') clipboard
  run -0 "$my" d rm web <<<y
  cmp <(printf '[rm]\n[--force]\n[%s]\n[%s]\n' "$web_id" "$other_id") invoked
}

@test "rm rejects a forged second row before copying or removing any container" {
  for pressed in ctrl-y ''; do
    key="$pressed" second_id=forged run -1 "$my" d rm web <<<y
    [[ $output == 'Unexpected selection from fzf.' && ! -e clipboard && ! -e invoked ]]
  done
}

@test "--here never falls through to the parent when the nested project has stopped" {
  export worker_dir="$project_dir/subproject"
  mkdir "$worker_dir"
  cd "$worker_dir" || return
  run -1 "$my" d exec --here api -- pwd
  [[ $output == *"current Compose project"* && ! -f "$fixture/invoked" ]]
  run -0 "$my" d list --here --all
  [[ $output == *'worker'* && $output != *'work-web-1'* ]]
}

@test "global cleanup commands reject --here on either side of the command" {
  for action in clean purge; do
    run -2 "$my" d --here "$action" <<<y
    run -2 "$my" d "$action" --here <<<y
  done
  [[ ! -f inspected ]]
}
