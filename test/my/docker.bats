#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  unset DOCKER_HOST DOCKER_CONTEXT
  cd -- "$BATS_TEST_TMPDIR" || return
  export PATH="$PWD:$PATH" project_dir="$PWD/Lee's project"
  mkdir "$project_dir"
  printf -v web_id '%064x' 17
  printf -v other_id '%064x' 23
  export web_id other_id
  cat >docker <<'SH'
#!/bin/bash
case "$*" in
"ps --quiet --no-trunc --filter status=running")
  [[ -n $empty ]] || printf '%s\n' "$web_id" "$other_id"
  exit "${list_status:-0}" ;;
"container inspect --format "*" $web_id $other_id")
  [[ -z $inspect_status ]] || exit "$inspect_status"
  cat <<EOF
{"id":"$web_id","name":"/work-web-1","project":"acme","service":"api","directory":"$project_dir","state":"running","ports":{"8080/tcp":[{"HostIp":"0.0.0.0","HostPort":"3000"}]$extra_ports}}
{"id":"$other_id","name":"/lab-web","project":"","service":"","directory":"","state":"running","ports":{}}
EOF
  ;;
"context inspect --format "*) echo "${endpoint:-unix:///var/run/docker.sock}" ;;
"exec "*|"logs "*) printf '[%s]\n' "$@"; exit "${action_status:-0}" ;;
*) echo "unexpected docker $*" >&2; exit 99 ;;
esac
SH
  cat >fzf <<'SH'
#!/bin/bash
rows=$(cat)
case "$rows" in
"$web_id"*|"$other_id"*) step=container; match=${target:-$web_id} ;;
[0-9]*) step=port; match=4000 ;;
*) step=action; match=${action:-logs} ;;
esac
printf '%s\n' "$rows" >"$step.rows"
printf '%s\n' "$@" >"$step.args"
[[ $cancel != "$step" ]] || exit "${picker_status:-130}"
grep "^$match" <<<"$rows" || exit 99
SH
  printf '#!/bin/bash\necho "wslview $*"\n' >wslview
  chmod +x docker fzf wslview
}

@test "my docker shows Compose services and standalone containers with a hidden log preview" {
  run -0 "$my" docker
  grep -F "$web_id"$'\t' container.rows | grep -F 'acme/api' | grep -F 3000 | grep -F work-web-1
  grep -F "$other_id"$'\t' container.rows | grep -F lab-web
  grep -F -- '--with-nth=2..' container.args
  grep -F 'hidden' container.args
  grep -F 'ctrl-p:toggle-preview' container.args
  grep -F 'docker logs --tail 30 {1} 2>&1' container.args
  [[ $(awk '{print $1}' action.rows | sort | xargs) == 'cd logs open shell' ]]
  [[ $output == $'[logs]\n[--tail]\n[100]\n[--follow]\n['"$web_id"']' ]]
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
  [[ $(awk '{print $1}' action.rows | sort | xargs) == 'logs shell' ]]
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

@test "unavailable actions fail and remote ports never open on localhost" {
  run -1 "$my" docker cd lab
  [[ $output == *"local Compose project directory"* ]]
  run -1 "$my" docker open lab
  [[ $output == *"published TCP port"* ]]
  project_dir="$PWD/missing" run -1 "$my" docker cd acme
  endpoint=ssh://host run -1 "$my" docker open acme
  [[ $output != *wslview* ]]
  endpoint=ssh://host run -0 "$my" docker acme
  [[ $(awk '{print $1}' action.rows | sort | xargs) == 'cd logs shell' ]]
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
