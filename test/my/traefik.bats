#!/usr/bin/env bats

bats_require_minimum_version 1.5.0

setup() {
  my="$BATS_TEST_DIRNAME/../../my/bin/my"
  unset DOCKER_HOST DOCKER_CONTEXT GIT_DIR GIT_WORK_TREE GIT_INDEX_FILE
  cd -- "$BATS_TEST_TMPDIR" || return
  export HOME="$PWD" PATH="$PWD:$PATH" GIT_CEILING_DIRECTORIES="$PWD"
  export routes="$HOME/.config/my/traefik/dynamic/routes.toml"
  cat >docker <<'SH'
#!/bin/bash
cd "$HOME" || exit 99
echo "$*" >>calls
case "$*" in
"context inspect "*) echo "dev ${endpoint:-unix:///var/run/docker.sock}" ;;
"ps --all "*)
  [[ ! -e proxy ]] || echo "proxy running ${owner:-${routes%/*}}" ;;
"port proxy 80/tcp") cat proxy ;;
"info --format "*) echo "Docker Desktop" ;;
"network ls "*) [[ ! -e network ]] || echo network-id ;;
"network create "*) touch network ;;
"network rm network-id") rm network ;;
"network inspect "*)
  members=()
  [[ ! -e proxy ]] || members+=('"proxy":{"Name":"traefik","EndpointID":"p"}')
  [[ ! -e connected ]] || members+=('"app":{"Name":"shop-web","EndpointID":"'"$(<connected)"'"}')
  IFS=,
  echo "{${members[*]}}" ;;
"network connect traefik app") echo new >connected ;;
"network disconnect network-id app") rm connected ;;
"run -d "*)
  [[ -z $fail ]] || exit 125
  [[ $* =~ (127\.0\.0\.1:[0-9]+):80 ]] || exit 98
  echo "${BASH_REMATCH[1]}" >proxy
  echo proxy ;;
"rm --force proxy") rm proxy ;;
"logs --tail 100 --follow proxy") echo "proxy log" ;;
"ps --quiet "*status=running) echo app ;;
"container inspect "*ExposedPorts*" app") echo '{"3000/tcp":{},"53/udp":{}}' ;;
"container inspect "*" app")
  echo '{"id":"app","name":"/shop-web","state":"running","project":"shop","service":"web"}' ;;
*) echo "unexpected docker $*" >&2; exit 99 ;;
esac
SH
  cat >fzf <<'SH'
#!/bin/bash
cat >"$HOME/rows"
[[ -z $cancel ]] || exit 130
if [[ $* == *"TCP > "* ]]; then
  head -1 "$HOME/rows"
  exit
fi
[[ $* != *--expect* ]] || printf '%s\0' "$key"
IFS= read -r -d '' row <"$HOME/rows"
printf '%s\0' "$row"
SH
  cat >curl <<'SH'
#!/bin/bash
printf '%s\n' "$@" >"$HOME/probe"
echo "${code:-200}"
SH
  cat >pbcopy <<'SH'
#!/bin/bash
cat >"$HOME/clipboard"
SH
  printf '#!/bin/bash\necho "open $*"\n' >wslview
  cat >lsof <<'SH'
#!/bin/bash
case "$*" in
  *"-iTCP:"*) [[ -z $absent ]] || exit 1; echo "n*:${3#-iTCP:}" ;;
  *"-Fpcn"*) printf 'p123\ncnode\nn*:5173\n' ;;
  *) [[ -n $listener ]] || exit 1; echo "n*:$listener" ;;
esac
SH
  chmod +x docker fzf curl pbcopy wslview lsof
  mkdir shop other
  cd shop || return
}

@test "traefik retries a failed start and checks the running proxy's actual port" {
  fail=1 run -1 "$my" traefik start
  [[ ! -e $HOME/proxy && ! -e $HOME/network ]]
  run -0 "$my" traefik start 9999
  run -0 "$my" traefik start
  [[ $output == *127.0.0.1:9999* ]]
  run -1 "$my" traefik start 8888
  [[ $output == *9999*8888* ]]
  [[ $(grep -c '^run ' "$HOME/calls") == 2 ]]
  grep -F -- '127.0.0.1:9999:80 traefik:v3' "$HOME/calls"
  run ! grep -E 'docker\.sock|--api|--providers\.docker' "$HOME/calls"
}

@test "a container owned by another configuration is never reused or removed" {
  echo 127.0.0.1:9988 >"$HOME/proxy"
  export owner=/unrelated
  run -1 "$my" traefik start
  [[ $output == *"not managed"* ]]
  run -1 "$my" traefik stop
  [[ -e $HOME/proxy ]]
  run ! grep -E '^(run|rm|network) ' "$HOME/calls"
}

@test "add starts Traefik, rejects conflicting routes and lists only this project with --here" {
  run -0 "$my" traefik add api 8080
  [[ $output == *http://api.shop.localhost:8888* ]]
  run -1 "$my" traefik add api 8081
  [[ $output == *8080*--host* ]]
  grep -F "Host(\`api.shop.localhost\`)" "$routes"
  grep -F 'http://host.docker.internal:8080' "$routes"
  cd ../other || return
  run -0 "$my" traefik add 5173
  run -0 "$my" traefik list --here
  [[ $output == *other.localhost:8888*5173* && $output != *api.shop* ]]
  run -0 "$my" traefik list
  [[ $output == *api.shop.localhost:8888*8080*other.localhost:8888*5173* ]]
}

@test "the picker opens and copies route URLs, and cancellation leaves routes alone" {
  run -0 "$my" traefik add 3000 --host demo
  cancel=1 run -0 "$my" traefik rm
  [[ -s $HOME/rows && ! -e $HOME/clipboard ]]
  run -0 "$my" traefik open
  [[ $output == 'open http://demo.localhost:8888' ]]
  key=ctrl-y run -0 "$my" traefik
  cmp <(printf http://demo.localhost:8888) "$HOME/clipboard"
  run -0 "$my" traefik copy 3000
  cmp <(printf http://demo.localhost:8888) "$HOME/clipboard"
}

@test "docker routes an unpublished TCP port and detaches only after the last route" {
  run -0 "$my" traefik docker api --container web
  [[ $output == *api.shop.localhost:8888*shop-web:3000* && -e $HOME/connected ]]
  grep -F 'http://shop-web:3000' "$routes"
  run -0 "$my" traefik docker admin --container web --port 9000
  run -0 "$my" traefik rm api
  [[ -e $HOME/connected ]]
  run -0 "$my" traefik rm admin
  [[ ! -e $HOME/connected && -e $HOME/proxy ]]
  run -0 "$my" traefik docker --container web
  run -0 "$my" traefik stop
  [[ ! -e $HOME/connected && ! -e $HOME/network && ! -e $HOME/proxy ]]
  run ! grep -F shop-web "$routes"
}

@test "rm and stop preserve existing connections and their network" {
  touch "$HOME/network"
  echo existing >"$HOME/connected"
  run -0 "$my" traefik docker --container web
  run -0 "$my" traefik rm shop
  [[ $(<"$HOME/connected") == existing ]]
  run -0 "$my" traefik docker --container web
  run -0 "$my" traefik stop
  [[ -e $HOME/connected && -e $HOME/network && ! -e $HOME/proxy ]]
  run ! grep -E '^network (connect|disconnect)' "$HOME/calls"
}

@test "rm leaves a replacement Docker endpoint alone" {
  run -0 "$my" traefik docker --container web
  [[ $(<"$HOME/connected") == new ]]
  echo reconnected >"$HOME/connected"
  run -0 "$my" traefik rm shop
  [[ $(<"$HOME/connected") == reconnected ]]
  run ! grep -F 'network disconnect' "$HOME/calls"
}

@test "doctor probes the proxy, reports upstream errors and supports troubleshooting with logs" {
  run -0 "$my" traefik add 3000
  run -0 "$my" traefik doctor
  [[ $output == *shop.localhost:8888*'HTTP 200'* ]]
  grep -Fx -- '-I' "$HOME/probe"
  grep -Fx 'Host: shop.localhost:8888' "$HOME/probe"
  grep -Fx 'http://127.0.0.1:8888/' "$HOME/probe"
  code=502 run -1 "$my" traefik doctor
  [[ $output == *shop.localhost*'HTTP 502'* ]]
  run -0 "$my" traefik logs
  [[ $output == 'proxy log' ]]
}

@test "invalid arguments and remote Docker contexts cannot start the proxy or run a child" {
  run -2 "$my" traefik start 0
  run -2 "$my" traefik add web 65536
  run -2 "$my" traefik run --
  [[ ! -e $HOME/calls ]]
  endpoint=ssh://remote run -1 "$my" traefik run -- touch ran
  [[ $output == *'local Docker'* && ! -e ran && ! -e $HOME/network ]]
}

@test "run returns the child's exit status and removes only its own route" {
  run -0 "$my" traefik add api 8080
  run -42 "$my" traefik run -- bash -c 'exit 42'
  listener=5173 run -23 "$my" traefik run web -- bash -s <<'SH'
for ((i=0; i<200; i++)); do
  grep -q web.shop.localhost "$routes" && exit 23
  sleep 0.01
done
exit 99
SH
  [[ $output == *web.shop.localhost:8888*5173* ]]
  grep -F api.shop.localhost "$routes"
  run ! grep -F web.shop.localhost "$routes"
}

@test "concurrent registrations preserve both routes and start a single proxy" {
  "$my" traefik add web 5173 &
  local web=$!
  "$my" traefik add api 8080 &
  local api=$!
  wait "$web"
  wait "$api"
  [[ $(grep -c '^run ' "$HOME/calls") == 1 ]]
  grep -F 'http://host.docker.internal:5173' "$routes"
  grep -F 'http://host.docker.internal:8080' "$routes"
  run -0 "$my" traefik status
  [[ $output == *'2 routes'* ]]
}

@test "add picks a listening host port and refuses missing listeners or a loop back to the proxy" {
  absent=1 run -1 "$my" traefik add 65530
  [[ $output == *'no visible TCP listener'* && ! -e $HOME/proxy ]]
  run -0 "$my" traefik add
  [[ $output == *'host.docker.internal:5173'* ]]
  run -1 "$my" traefik add web 8888
  [[ $output == *'own port'* ]]
  rm "$HOME/proxy"
  run -1 "$my" traefik start 5173
  [[ $output == *'different port'* && ! -e $HOME/proxy ]]
}

@test "a different local Docker endpoint cannot clear another daemon's routes" {
  run -0 "$my" traefik add 3000
  endpoint=unix:///other.sock run -1 "$my" traefik stop
  [[ -e $HOME/proxy && $output == *'switch Docker'* ]]
  grep -F 'http://host.docker.internal:3000' "$routes"
}
